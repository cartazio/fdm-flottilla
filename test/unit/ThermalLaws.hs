{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module ThermalLaws (run) where

import Fleetholm.Runtime.Thermal.Control qualified as C
import Fleetholm.Runtime.Thermal.Output qualified as O
import Fleetholm.Runtime.Thermal.Types qualified as T
import Control.Monad (foldM, unless)
import Data.List (isPrefixOf)
import Fleetholm.Diagnostic
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check name ok = unless ok (fail name)

must :: String -> Maybe a -> IO a
must name = maybe (fail name) pure

valid :: Validate a -> IO a
valid input = case runValidation input of
    Report _ (Right value) -> pure value
    report -> fail (show (reportDiagnostics report))

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

here :: Span
here = Span (Source "thermal-review" 1) 1 1

sample :: Double -> Double -> IO T.Sample
sample time temp = T.Sample <$> must "time" (T.sampleTime time) <*> must "temperature" (T.temperature temp)

close :: Double -> Double -> Bool
close a b = abs (a - b) <= 1e-12 * max 1 (max (abs a) (abs b))

data Controller = PID C.PID C.PIDState | Relay C.Relay C.RelayState

configuration :: [Double] -> IO (Controller, O.OutputPolicy, O.OutputState)
configuration [algorithm,kp,ki,kd,power,smooth,band,delay] = do
    maximumPower <- must "power" (T.powerLimit power)
    -- Klipper's numeric convention and refresh constants belong to this adapter.
    policy <- valid (O.outputPolicy here (O.PolicySpec maximumPower delay 3 (3 * delay + 0.001) 0.05 O.CoalesceInhibited))
    controller <- if algorithm == 0 then do
        parameters <- valid (C.pid here (C.PIDSpec (kp / 255) (ki / 255) (kd / 255) maximumPower smooth))
        seed <- sample 0 25
        pure (PID parameters (C.startPID seed))
      else do
        parameters <- valid (C.relay here maximumPower band)
        pure (Relay parameters C.Resting)
    pure (controller, policy, O.initialOutput)
configuration row = fail ("bad configuration: " ++ show row)

observe :: Int -> (Controller, O.OutputPolicy, O.OutputState) -> [Double]
    -> IO (Controller, O.OutputPolicy, O.OutputState)
observe number (controller, policy, outputState)
    [time,temp,target,lease,demand,derivative,integral,heating,lastPwm,nextPwm,emitTime,emitValue] = do
    reading <- sample time temp
    setpoint <- must "target" (T.temperature target)
    (requested, next, actualDerivative, actualIntegral, actualHeating) <- case controller of
        PID parameters state -> do
            (power, updated) <- right (C.updatePID parameters setpoint reading state)
            let memory = C.pidMemory updated
            pure (power, PID parameters updated, C.temperatureDerivative memory, C.integratedError memory, 0)
        Relay parameters state -> do
            (power, updated) <- right (C.updateRelay parameters setpoint (T.sampleTemperature reading) state)
            pure (power, Relay parameters updated, 0, 0, if updated == C.Heating then 1 else 0)
    permission <- if target <= 0 || lease < 0 then pure O.Inhibit
        else O.PermitUntil <$> must "lease" (T.sampleTime lease)
    let authorized = O.authorize permission (T.sampleAt reading) requested
    (scheduled, updatedOutput) <- right (O.schedule policy authorized outputState)
    let memory = O.outputMemory updatedOutput
        (actualTime, actualValue) = case scheduled of
            Nothing -> (-1,-1)
            Just output -> (T.timeSeconds (O.scheduledAt output), T.dutyFraction (O.scheduledDuty output))
        actual = [T.dutyFraction requested,actualDerivative,actualIntegral,actualHeating,
                  T.dutyFraction (O.lastDuty memory),T.timeSeconds (O.refreshAt memory),actualTime,actualValue]
        expected = [demand,derivative,integral,heating,lastPwm,nextPwm,emitTime,emitValue]
    check ("thermal upstream row " ++ show number ++ " expected " ++ show expected ++ " actual " ++ show actual)
        (and (zipWith close actual expected) && ((emitTime < 0) == (actualTime < 0)))
    pure (next,policy,updatedOutput)
observe _ _ row = fail ("bad sample row: " ++ show row)

reference :: IO ()
reference = do
    contents <- readFile "research/generated/thermal_reference_v1_20261104T223740NYC_588f0f940bf5.txt"
    let rows = lines contents
    check "reference fixture retains every case" (length (filter (isPrefixOf "case ") rows) == 53)
    check "reference fixture retains every observation"
        (length (filter (\text -> not ("#" `isPrefixOf` text || "case " `isPrefixOf` text)) rows) == 3887)
    _ <- foldM line Nothing (zip [1..] (lines contents))
    pure ()
  where
    line state (_, text) | "#" `isPrefixOf` text = pure state
    line _ (_, text) | "case " `isPrefixOf` text = do
        values <- must "configuration syntax" (readMaybe (drop 5 text))
        Just <$> configuration values
    line Nothing _ = fail "sample before configuration"
    line (Just state) (number,text) = do
        values <- must "sample syntax" (readMaybe text)
        Just <$> observe number state values

run :: IO ()
run = do
    limit <- must "limit" (T.powerLimit 1)
    p <- valid (C.pid here (C.PIDSpec 0 0.5 0 limit 1))
    seed <- sample 0 25
    a <- sample 1 25
    target <- must "target" (T.temperature 26)
    (power, state) <- right (C.updatePID p target a (C.startPID seed))
    check "integral contribution has declared units" (T.dutyFraction power == 0.5 && C.integratedError (C.pidMemory state) == 1)
    high <- must "high target" (T.temperature 100)
    b <- sample 2 25
    (clipped, saturated) <- right (C.updatePID p high b state)
    check "output remains bounded" (T.dutyFraction clipped == 1)
    -- Integral cap itself can produce exactly the actuator limit; this is an
    -- accepted integral update, not the output-saturation branch.
    check "integral cap is distinct from output anti-windup" (C.integratedError (C.pidMemory saturated) == 2)
    proportional <- valid (C.pid here (C.PIDSpec 1 0.5 0 limit 1))
    (_, frozen) <- right (C.updatePID proportional high a (C.startPID seed))
    check "strict output saturation retains previous integral" (C.integratedError (C.pidMemory frozen) == 0)
    check "duplicate sample timestamp rejected" (C.updatePID p target a state == Left T.TimeDidNotAdvance)
    check "temperature and power constructors enforce domain bounds"
        (T.temperature (-274) == Nothing && T.powerLimit 0 == Nothing && T.duty 1.1 == Nothing)
    let malformed = runValidation (C.pid here (C.PIDSpec (-1) (0/0) (-2) limit 0))
    check "independent control-parameter errors accumulate" (length (reportDiagnostics malformed) == 4)
    now <- must "now" (T.sampleTime 5)
    later <- must "later" (T.sampleTime 5.25)
    full <- must "full" (T.duty 1)
    check "lease is valid at its endpoint" (O.authorizedDuty (O.authorize (O.PermitUntil now) now full) == full)
    check "expired lease inhibits output" (O.authorizedDuty (O.authorize (O.PermitUntil now) later full) == T.off)
    check "inhibition independent of control state" (O.authorizedDuty (O.authorize O.Inhibit now full) == T.off)
    let spec = O.PolicySpec limit 0.3 3 0.901 0.05 O.CoalesceInhibited
    coalescing <- valid (O.outputPolicy here spec)
    immediate <- valid (O.outputPolicy here spec { O.inhibitPolicy = O.EmitInhibited })
    small <- must "small duty" (T.duty 0.03)
    -- Set an active output, then a small one after the refresh boundary.
    (Just _, active) <- right (O.schedule coalescing (O.authorize (O.PermitUntil now) now full) O.initialOutput)
    at8 <- must "time8" (T.sampleTime 8)
    at9 <- must "time9" (T.sampleTime 9)
    (Just _, low) <- right (O.schedule coalescing (O.authorize (O.PermitUntil at9) at8 small) active)
    let withdrawn = O.authorize O.Inhibit at9 full
    (legacyOutput, legacyState) <- right (O.schedule coalescing withdrawn low)
    (newOutput, newState) <- right (O.schedule immediate withdrawn low)
    check "compatibility policy can suppress an inhibited transition to zero"
        (legacyOutput == Nothing && T.dutyFraction (O.lastDuty (O.outputMemory legacyState)) == 0.03)
    check "alternative policy emits zero on withdrawal despite small change"
        (case newOutput of Just output -> O.scheduledDuty output == T.off; _ -> False)
    check "emitted zero updates scheduling state" (O.lastDuty (O.outputMemory newState) == T.off)
    putStrLn ("thermal inhibition witness: coalescing=" ++ show legacyOutput
        ++ "; emit-on-withdrawal=" ++ show newOutput)
    let invalidPolicy = runValidation (O.outputPolicy here spec {O.outputLifetime = 0/0})
    check "invalid lifetime does not invent a dependent refresh error"
        (length (reportDiagnostics invalidPolicy) == 1)
    reference
    putStrLn "thermal: 53 sequences / 3887 observations match pinned control-state and scheduled-output fixtures"
    putStrLn "thermal: typed boundaries and independent configuration errors checked; no thermal-plant or hardware claim"
