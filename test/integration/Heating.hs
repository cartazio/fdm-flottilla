{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Heating (run) where

import Control.Monad (foldM, unless)
import Data.Map.Strict qualified as Map
import Fleetholm.Config.Klipper qualified as Config
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Heater qualified as ConfigHeater
import Fleetholm.Host.Klipper.Heaters qualified as H
import Fleetholm.Host.Klipper.Program qualified as P
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics (seconds)
import Fleetholm.Runtime.Thermal.Control qualified as C
import Fleetholm.Runtime.Thermal.Heater qualified as Heater
import Fleetholm.Runtime.Thermal.Output qualified as O
import Fleetholm.Runtime.Thermal.Types qualified as T

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
report :: Report a -> IO a
report (Report _ result) = right result
valid :: Validate a -> IO a
valid input = case runValidation input of
    Report _ (Right value) -> pure value
    rejected -> fail (show (reportDiagnostics rejected))
temperature :: Double -> IO T.Temperature
temperature = maybe (fail "temperature fixture") pure . T.temperature
sample :: Double -> Double -> IO T.Sample
sample at degrees = T.Sample <$> maybe (fail "sample time fixture") pure (T.sampleTime at) <*> temperature degrees
here :: Span
here = Span (Source "heating-test" 1) 1 1

run :: IO ()
run = do
    low <- temperature 0
    high <- temperature 300
    initial <- sample 0 25
    settings <- valid (Heater.settings here low high (seconds 1))
    limit <- maybe (fail "power fixture") pure (T.powerLimit 1)
    gains <- valid (C.pid here (C.PIDSpec 0.04 0.01 0.05 limit 1))
    settling <- valid (Heater.settling here 1 0.1)
    policy <- valid (O.outputPolicy here (O.PolicySpec limit 0.1 3 0.5 0.05 O.EmitInhibited))
    hotend <- right (Heater.begin settings (Heater.PID gains settling) policy initial)
    relay <- valid (C.relay here limit 2)
    bedConfig <- report (Config.parse "heater.cfg"
        "[heater_bed]\nmin_temp: 0\nmax_temp: 300\ncontrol: watermark\n")
        >>= report . ConfigHeater.configuration O.EmitInhibited (seconds 0.1) "heater_bed"
    bed <- right (ConfigHeater.begin bedConfig initial)
    registry <- right (H.heaters (Map.fromList [("extruder",hotend),("extruder1",hotend),("heater_bed",bed)])
        (Map.fromList [(0,"extruder"),(1,"extruder1")]) (Just 0) (Just "heater_bed"))
    program <- case P.prepareText "heat.gcode" "M140 S60\nM109 S200\n" of
        Report _ result -> right result
    let IR.Program nodes = program
        requests = [request | Located _ (IR.Embedded (P.Service request)) <- nodes]
    (waits,started) <- foldM (\(waits,state) request -> do
        (wait,next) <- case request of
            P.SetTarget selector target -> (Nothing,) <$> right (H.setTarget selector target state)
            P.SetAndWait selector target -> right (H.setAndWait selector target state)
            _ -> fail "heating fixture contains a non-heating request"
        pure (maybe waits (:waits) wait,next)) ([],registry) requests
    wait <- case waits of [one] -> pure one; _ -> fail "one hotend wait expected"
    check "M109 resolves the active heater once" (H.waitingOn wait == "extruder")
    check "a cold heater keeps M109 pending" . not =<< right (H.ready wait started)
    switched <- right (H.activate 1 started)
    atTarget <- sample 60 200
    (_,rising) <- right (H.observe "extruder" (O.PermitUntil (T.sampleAt atTarget)) atTarget switched)
    check "being at target with a steep measured slope is not PID settling" . not =<< right (H.ready wait rising)
    stable <- sample 61 200
    (_,settled) <- right (H.observe "extruder" (O.PermitUntil (T.sampleAt stable)) stable rising)
    check "M109 completes for its original heater after active-tool change" =<< right (H.ready wait settled)
    check "unselected extruder remains at its seed temperature"
        (fmap (T.celsius . Heater.smoothed) (Map.lookup "extruder1" (H.status settled)) == Just 25)

    -- The assembled service agrees with its component control and scheduling
    -- laws, including smoothing, output suppression, and permission withdrawal.
    target <- temperature 200
    enabled <- right (Heater.setTarget (Heater.Temperature target) hotend)
    _ <- foldM (compareStep gains policy target)
        (enabled,C.startPID initial,O.initialOutput,25,0)
        [(0.25,25.5,True),(0.5,26,True),(1,27,True),(30,85,True),(60,145,True)
        ,(90,199,True),(91,200,True),(92,200,True),(93,200,False)]

    demand <- sample 0.5 25
    (powered,heating) <- right (H.observe "heater_bed" (O.PermitUntil (T.sampleAt demand)) demand started)
    check "bed request reaches the existing relay and output scheduler"
        (fmap (T.dutyFraction . O.scheduledDuty) powered == Just 1)
    offState <- right (H.setTarget P.Bed P.Off heating)
    (offWait,_) <- right (H.setAndWait P.Bed low heating)
    check "a zero target creates no thermal wait" (offWait == Nothing)
    next <- sample 1 25
    (zero,_) <- right (H.observe "heater_bed" (O.PermitUntil (T.sampleAt next)) next offState)
    check "off inhibits the relay even while below its old target"
        (fmap (T.dutyFraction . O.scheduledDuty) zero == Just 0)
    tooHot <- temperature 301
    check "configured target range is enforced before state replacement" $ case H.setTarget P.Bed (P.Temperature tooHot) heating of
        Left (H.HeaterProblem "heater_bed" (Heater.TargetOutsideRange _)) -> True
        _ -> False
    badReading <- sample 1 301
    check "sensor range violations remain explicit faults" $ case H.observe "heater_bed" O.Inhibit badReading heating of
        Left (H.HeaterProblem "heater_bed" (Heater.SensorOutsideRange _)) -> True
        _ -> False
    check "repeated sample time is rejected by the composed service" $ case H.observe "heater_bed" O.Inhibit demand heating of
        Left (H.HeaterProblem "heater_bed" (Heater.ControlFault T.TimeDidNotAdvance)) -> True
        _ -> False
    check "unknown indexed extruder with an off request is a Klipper no-op" $ case H.setTarget (P.Extruder 4) P.Off registry of
        Right _ -> True
        _ -> False
    check "unknown indexed extruder with a positive request is an error" $ case H.setTarget (P.Extruder 4) (P.Temperature target) registry of
        Left _ -> True
        _ -> False
    -- The reusable service can heat a cold environment toward a subzero
    -- setpoint. Klipper's nonpositive-target convention stays at its boundary.
    coldLow <- temperature (-50)
    coldTarget <- temperature (-10)
    coldSeed <- sample 0 (-30)
    coldSettings <- valid (Heater.settings here coldLow high (seconds 1))
    cold <- right (Heater.begin coldSettings (Heater.Relay relay) policy coldSeed)
        >>= right . Heater.setTarget (Heater.Temperature coldTarget)
    coldReading <- sample 1 (-30)
    let coldPermission = O.PermitUntil (T.sampleAt coldReading)
    (coldOutput,_) <- right (Heater.observe coldPermission coldReading cold)
    check "a physical subzero target is distinct from Off"
        (fmap (T.dutyFraction . O.scheduledDuty) coldOutput == Just 1)
    coldRegistry <- right (H.heaters (Map.singleton "chamber" cold) Map.empty Nothing Nothing)
    (compatOutput,_) <- right (H.observe "chamber" coldPermission coldReading coldRegistry)
    check "the Klipper adapter retains its nonpositive-target inhibition" (compatOutput == Nothing)
    bedTarget <- temperature 60
    (bedWait,bedWaiting) <- right (H.setAndWait P.Bed bedTarget registry)
    bedHandle <- maybe (fail "bed wait expected") pure bedWait
    near <- sample 120 58
    (_,nearTarget) <- right (H.observe "heater_bed" (O.PermitUntil (T.sampleAt near)) near bedWaiting)
    check "relay readiness uses its lower hysteresis boundary" =<< right (H.ready bedHandle nearTarget)
    upper <- sample 135 62
    (resting,_) <- right (H.observe "heater_bed" (O.PermitUntil (T.sampleAt upper)) upper nearTarget)
    check "the relay turns off at its upper hysteresis boundary"
        (fmap O.scheduledDuty resting == Just T.off)
    check "configuration errors accumulate independently"
        (length (reportDiagnostics (runValidation (Heater.settings here high low (seconds 0)))) == 2)
    check "registry construction rejects dangling heater bindings" $ case H.heaters Map.empty (Map.singleton 0 "missing") (Just 0) Nothing of
        Left (H.UnknownHeater "missing") -> True
        _ -> False
    pidConfig <- report (Config.parse "heater.cfg"
        "[extruder]\nmin_temp: 0\nmax_temp: 300\ncontrol: pid\npid_Kp: 1\npid_Ki: 0\npid_Kd: 0\n")
        >>= report . ConfigHeater.configuration O.EmitInhibited (seconds 0.1) "extruder"
    configured <- right (ConfigHeater.begin pidConfig initial)
        >>= right . Heater.setTarget (Heater.Temperature target)
    (configuredOutput,_) <- right (Heater.observe (O.PermitUntil (T.sampleAt next)) next configured)
    check "Klipper PID configuration scaling happens exactly once"
        (maybe False (\output -> abs (T.dutyFraction (O.scheduledDuty output) - 175/255) < 1e-12) configuredOutput)
    badConfig <- report (Config.parse "bad-heater.cfg"
        "[extruder]\nmin_temp: bad\nmax_temp: 300\ncontrol: pid\npid_Kp: bad\npid_Ki: bad\npid_Kd: 0\n")
    check "independent thermal configuration errors retain source locations"
        (map (sourceLine . source . diagnosticSpan)
            (reportDiagnostics (ConfigHeater.configuration O.EmitInhibited (seconds 0.1) "extruder" badConfig)) == [2,5,6])
    check "sensor timing errors accumulate with configuration field errors"
        (map diagnosticCode (reportDiagnostics (ConfigHeater.configuration O.EmitInhibited (seconds 0) "extruder" badConfig))
            == ["sensor-report-period","invalid-number","invalid-number","invalid-number"])
    putStrLn "heating: prepared commands through target selection, sampled regulation, scheduled output and heater-bound waits passed"

compareStep :: C.PID -> O.OutputPolicy -> T.Temperature
    -> (Heater.Heater,C.PIDState,O.OutputState,Double,Double)
    -> (Double,Double,Bool)
    -> IO (Heater.Heater,C.PIDState,O.OutputState,Double,Double)
compareStep gains policy target (heater,control,output,smoothed,previous) (at,degrees,allowed) = do
    reading <- sample at degrees
    let permission = if allowed then O.PermitUntil (T.sampleAt reading) else O.Inhibit
    (demand,nextControl) <- right (C.updatePID gains target reading control)
    (expected,nextOutput) <- right (O.schedule policy (O.authorize permission (T.sampleAt reading) demand) output)
    (actual,next) <- right (Heater.observe permission reading heater)
    let filtered = smoothed + (degrees-smoothed) * min (at-previous) 1
    check "heater service preserves the control/output composition" (actual == expected)
    check "sample smoothing uses actual elapsed time" (abs (T.celsius (Heater.smoothed (Heater.status next))-filtered) < 1e-10)
    pure (next,nextControl,nextOutput,filtered,at)
