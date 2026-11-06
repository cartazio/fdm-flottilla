{-# LANGUAGE OverloadedStrings #-}
-- Pure sampled control laws. No actuator authorization, scheduling or IO.
-- Author: Carter Schonwald
-- Behavioral reference: heaters.py at 0cee841e31d701595b3e509a0b502f6e320f52a8.
-- Initialization and gains are explicit inputs; no ambient-time sentinel or
-- Klipper configuration scaling is built into these kernels.
module Fleetholm.Runtime.Thermal.Control
    ( PIDSpec (..), PID, pid, PIDState, startPID, PIDMemory (..), pidMemory, updatePID
    , Relay, relay, relayBand, RelayState (..), updateRelay
    ) where

import Fleetholm.Runtime.Thermal.Types
import Fleetholm.Diagnostic

-- Gains act on Celsius error, Celsius-seconds accumulated error, and measured
-- Celsius/second respectively, producing normalized duty. Configuration-specific
-- scaling is outside this record; it is not a bag of upstream option spellings.
data PIDSpec = PIDSpec
    { proportionalGain :: !Double, integralGain :: !Double, derivativeGain :: !Double
    , pidPowerLimit :: !PowerLimit, derivativeHorizon :: !Double
    } deriving (Eq, Show)

data PID = PID !Double !Double !Double !PowerLimit !Double !Double
    deriving (Eq, Show)

-- Independent parameter faults accumulate. The integral bound is derived only
-- when its gain is admissible, avoiding a duplicate error for an invalid gain.
pid :: Span -> PIDSpec -> Validate PID
pid loc spec = PID
    <$> nonnegative "proportional-gain" (proportionalGain spec)
    <*> nonnegative "integral-gain" (integralGain spec)
    <*> nonnegative "derivative-gain" (derivativeGain spec)
    <*> pure (pidPowerLimit spec)
    <*> positive "derivative-horizon" (derivativeHorizon spec)
    <*> integralBound
  where
    nonnegative name x
        | finite x && x >= 0 = pure x
        | otherwise = failure loc name "expected a finite nonnegative value"
    positive name x
        | finite x && x > 0 = pure x
        | otherwise = failure loc name "expected a finite positive value"
    i = integralGain spec
    bound = maximumPower (pidPowerLimit spec) / i
    integralBound
        | not (finite i) || i <= 0 = pure 0
        | finite bound = pure bound
        | otherwise = failure loc "integral-bound" "derived integral bound is not finite"

data PIDState = PIDState !Sample !Double !Double deriving (Eq, Show)
data PIDMemory = PIDMemory
    { previousSample :: !Sample, temperatureDerivative :: !Double, integratedError :: !Double }
    deriving (Eq, Show)

startPID :: Sample -> PIDState
startPID seed = PIDState seed 0 0

pidMemory :: PIDState -> PIDMemory
pidMemory (PIDState previous slope accumulated) = PIDMemory previous slope accumulated

-- Derivative is of measured temperature, not setpoint error. Its weighted
-- finite-difference estimate uses the actual sample interval. Integration is
-- bounded first; the candidate integral is retained only when output did not
-- clip. These are separate operations even when both happen at the same limit.
-- Rejecting non-increasing sample time and numerical overflow is candidate
-- policy, not a claim to reproduce upstream behavior outside the valid domain.
updatePID :: PID -> Temperature -> Sample -> PIDState -> Either Fault (Duty, PIDState)
updatePID (PID kp ki kd limit horizon integralMax) target current (PIDState previous slope accumulated)
    | elapsed <= 0 = Left TimeDidNotAdvance
    | not (all finite [elapsed, change, derivative, error', rawIntegral, control]) = Left NumericalOverflow
    | otherwise = do
        output <- maybe (Left NumericalOverflow) Right (duty bounded)
        let retained = if control == bounded then candidateIntegral else accumulated
        pure (output, PIDState current derivative retained)
  where
    elapsed = timeSeconds (sampleAt current) - timeSeconds (sampleAt previous)
    change = celsius (sampleTemperature current) - celsius (sampleTemperature previous)
    derivative
        | elapsed >= horizon = change / elapsed
        | otherwise = (slope * (horizon - elapsed) + change) / horizon
    error' = celsius target - celsius (sampleTemperature current)
    rawIntegral = accumulated + error' * elapsed
    candidateIntegral = max 0 (min integralMax rawIntegral)
    control = kp * error' + ki * candidateIntegral - kd * derivative
    bounded = max 0 (min (maximumPower limit) control)

data Relay = Relay !PowerLimit !Double deriving (Eq, Show)
data RelayState = Resting | Heating deriving (Eq, Show)

relayBand :: Relay -> Double
relayBand (Relay _ band) = band

relay :: Span -> PowerLimit -> Double -> Validate Relay
relay loc limit band
    | finite band && band > 0 = pure (Relay limit band)
    | otherwise = failure loc "hysteresis-band" "expected a finite positive band"

updateRelay :: Relay -> Temperature -> Temperature -> RelayState -> Either Fault (Duty, RelayState)
updateRelay (Relay limit band) target observed state
    | not (finite lower && finite upper) = Left NumericalOverflow
    | otherwise = do
        output <- maybe (Left NumericalOverflow) Right
            (duty (if next == Heating then maximumPower limit else 0))
        pure (output, next)
  where
    lower = celsius target - band
    upper = celsius target + band
    next = case state of
        Heating | celsius observed >= upper -> Resting
        Resting | celsius observed <= lower -> Heating
        _ -> state
