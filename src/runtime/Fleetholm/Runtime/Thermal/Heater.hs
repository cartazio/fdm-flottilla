{-# LANGUAGE OverloadedStrings #-}
-- Provisional sampled heater service; observations are supplied by sensor IO.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Thermal.Heater
    ( Target (..), Settings, settings, Settling, settling, Regulation (..)
    , Heater, Problem (..), Snapshot (..), begin, setTarget, observe, status, ready
    ) where

import Data.Bifunctor (first)
import Fleetholm.Diagnostic
import Fleetholm.Mechanics (Quantity, Time, inSeconds)
import Fleetholm.Runtime.Thermal.Control qualified as C
import Fleetholm.Runtime.Thermal.Output qualified as O
import Fleetholm.Runtime.Thermal.Types qualified as T

data Target = Off | Temperature !T.Temperature deriving (Eq, Show)
data Settings = Settings !T.Temperature !T.Temperature !(Quantity Time Double)
data Settling = Settling !Double !Double
data Regulation = PID !C.PID !Settling | Relay !C.Relay
data Loop = PIDLoop !C.PID !Settling !C.PIDState | RelayLoop !C.Relay !C.RelayState

-- Celsius differences and Celsius/second respectively. These are readiness
-- tolerances, independent of the controller gains and sensor accuracy.
settling :: Span -> Double -> Double -> Validate Settling
settling loc delta slope = Settling <$> tolerance "settling-temperature" delta
    <*> tolerance "settling-slope" slope
  where
    tolerance name value
        | T.finite value && value >= 0 = pure value
        | otherwise = failure loc name "expected a finite nonnegative tolerance"

settings :: Span -> T.Temperature -> T.Temperature -> Quantity Time Double -> Validate Settings
settings loc low high smooth = range *> horizon *> pure (Settings low high smooth)
  where
    range | T.celsius low < T.celsius high = pure ()
          | otherwise = failure loc "temperature-range" "minimum temperature must be below maximum"
    horizon | T.finite (inSeconds smooth) && inSeconds smooth > 0 = pure ()
            | otherwise = failure loc "temperature-smoothing" "smoothing time must be finite and positive"

data Heater = Heater
    { limits :: !Settings, loop :: !Loop, policy :: !O.OutputPolicy
    , currentTarget :: !Target, lastReading :: !T.Sample, filtered :: !T.Temperature
    , lastOutput :: !O.OutputState }
data Problem = TargetOutsideRange !T.Temperature | SensorOutsideRange !T.Temperature
    | ControlFault !T.Fault deriving (Eq, Show)
data Snapshot = Snapshot
    { target :: !Target, reading :: !T.Sample, smoothed :: !T.Temperature
    , power :: !T.Duty, busy :: !Bool } deriving (Eq, Show)

begin :: Settings -> Regulation -> O.OutputPolicy -> T.Sample -> Either Problem Heater
begin config regulation output seed = do
    checkReading config seed
    let control = case regulation of
            PID gains tolerance -> PIDLoop gains tolerance (C.startPID seed)
            Relay parameters -> RelayLoop parameters C.Resting
    pure (Heater config control output Off seed (T.sampleTemperature seed) O.initialOutput)

setTarget :: Target -> Heater -> Either Problem Heater
setTarget requested heater = case requested of
    Temperature degrees | not (within (limits heater) degrees) -> Left (TargetOutsideRange degrees)
    _ -> Right heater {currentTarget=requested}

within :: Settings -> T.Temperature -> Bool
within (Settings low high _) value = T.celsius low <= T.celsius value && T.celsius value <= T.celsius high

checkReading :: Settings -> T.Sample -> Either Problem ()
checkReading config sample
    | within config (T.sampleTemperature sample) = Right ()
    | otherwise = Left (SensorOutsideRange (T.sampleTemperature sample))

-- This is a pure service transition, not an IO transaction. A returned output
-- must be delivered by its owner; an error must reach the owner's fault path.
-- Sensor conversion, liveness leases, fault shutdown and MCU clock translation
-- remain the responsibilities of that owner. No temperature is synthesized.
observe :: O.Permission -> T.Sample -> Heater -> Either Problem (Maybe O.Scheduled,Heater)
observe permission sample heater = do
    checkReading (limits heater) sample
    if elapsed <= 0 then Left (ControlFault T.TimeDidNotAdvance) else pure ()
    -- Inactive control memory currently follows Klipper's zero-setpoint
    -- convention; samples still update the derivative and integral history.
    -- The explicit Off state inhibits output regardless of that computation.
    setpoint <- case currentTarget heater of
        Temperature degrees -> Right degrees
        Off -> maybe (Left (ControlFault T.NumericalOverflow)) Right (T.temperature 0)
    (demand,nextLoop) <- first ControlFault $ case loop heater of
        PIDLoop gains tolerance state -> do
            (output,next) <- C.updatePID gains setpoint sample state
            pure (output,PIDLoop gains tolerance next)
        RelayLoop parameters state -> do
            (output,next) <- C.updateRelay parameters setpoint (T.sampleTemperature sample) state
            pure (output,RelayLoop parameters next)
    let effectivePermission = case currentTarget heater of Off -> O.Inhibit; Temperature _ -> permission
        authorization = O.authorize effectivePermission (T.sampleAt sample) demand
    (scheduled,output) <- first ControlFault (O.schedule (policy heater) authorization (lastOutput heater))
    smoothed' <- maybe (Left (ControlFault T.NumericalOverflow)) Right (T.temperature nextTemperature)
    pure (scheduled,heater {loop=nextLoop,lastReading=sample,filtered=smoothed',lastOutput=output})
  where
    elapsed = T.timeSeconds (T.sampleAt sample) - T.timeSeconds (T.sampleAt (lastReading heater))
    Settings _ _ smooth = limits heater
    old = T.celsius (filtered heater)
    nextTemperature = old + (T.celsius (T.sampleTemperature sample)-old) * min (elapsed / inSeconds smooth) 1

-- Off has no settling requirement. This tests the current request, not whether
-- some earlier target was reached; cancellation of command waits is an owner
-- policy and must not be inferred as evidence of reaching that earlier target.
ready :: Heater -> Bool
ready heater = case currentTarget heater of
    Off -> True
    Temperature desired -> case loop heater of
        PIDLoop _ (Settling delta slope) memory ->
            abs (T.celsius desired - T.celsius (filtered heater)) <= delta
            && abs (C.temperatureDerivative (C.pidMemory memory)) <= slope
        RelayLoop parameters _ -> T.celsius (filtered heater) >= T.celsius desired - C.relayBand parameters

-- Power is the last scheduled duty, not a measurement of delivered power.
-- Readiness concerns the most recent observation; it asserts no freshness.
status :: Heater -> Snapshot
status heater = Snapshot (currentTarget heater) (lastReading heater) (filtered heater)
    (O.lastDuty (O.outputMemory (lastOutput heater))) (not (ready heater))
