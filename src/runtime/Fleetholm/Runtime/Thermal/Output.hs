{-# LANGUAGE OverloadedStrings #-}
-- Authorization and scheduling are independent of the chosen control law.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Thermal.Output
    ( Permission (..), Authorization, authorize, authorizedDuty
    , InhibitPolicy (..), PolicySpec (..), OutputPolicy, outputPolicy
    , OutputState, initialOutput, OutputMemory (..), outputMemory
    , Scheduled (..), schedule
    ) where

import Fleetholm.Runtime.Thermal.Types
import Fleetholm.Diagnostic

-- A validity interval supplied by the runtime; this pure gate neither samples
-- host liveness nor chooses the policy for renewing permission.
data Permission = Inhibit | PermitUntil !SampleTime deriving (Eq, Show)

-- Retain the reason for zero so output coalescing need not erase withdrawal of
-- authorization. The constructor is hidden; scheduling consumes the decision.
data Decision = Allowed !Duty | Inhibited deriving (Eq, Show)
data Authorization = Authorization !SampleTime !Decision deriving (Eq, Show)

authorize :: Permission -> SampleTime -> Duty -> Authorization
authorize Inhibit now _ = Authorization now Inhibited
authorize (PermitUntil expiry) now requested
    | now <= expiry = Authorization now (Allowed requested)
    | otherwise = Authorization now Inhibited

authorizedDuty :: Authorization -> Duty
authorizedDuty (Authorization _ (Allowed requested)) = requested
authorizedDuty (Authorization _ Inhibited) = off

-- Both alternatives are explicit and provisional. CoalesceInhibited matches
-- the inspected upstream gate; EmitInhibited changes its small-output behavior.
data InhibitPolicy = CoalesceInhibited | EmitInhibited deriving (Eq, Show)

data PolicySpec = PolicySpec
    { outputLimit :: !PowerLimit, outputDelay :: !Double
    , outputLifetime :: !Double, refreshLead :: !Double
    , minimumChangeFraction :: !Double
    , inhibitPolicy :: !InhibitPolicy
    } deriving (Eq, Show)

data OutputPolicy = OutputPolicy !PowerLimit !Double !Double !Double !Double !InhibitPolicy
    deriving (Eq, Show)

-- The representation contains explicit timing/refresh policy, not firmware
-- command names or a hard-coded MAX_HEAT_TIME. A backend must establish that
-- these values match its actuator semantics before live use.
outputPolicy :: Span -> PolicySpec -> Validate OutputPolicy
outputPolicy loc spec = ordering *> (OutputPolicy
    <$> pure (outputLimit spec)
    <*> value "output-delay" (>= 0) (outputDelay spec)
    <*> value "output-lifetime" (> 0) (outputLifetime spec)
    <*> value "refresh-lead" (>= 0) (refreshLead spec)
    <*> value "minimum-change" (\x -> x >= 0 && x <= 1) (minimumChangeFraction spec)
    <*> pure (inhibitPolicy spec))
  where
    value name predicate x
        | finite x && predicate x = pure x
        | otherwise = failure loc name "value is not finite or is outside its admissible range"
    lifetime = outputLifetime spec
    lead = refreshLead spec
    ordering
        | finite lifetime && lifetime > 0 && finite lead && lead >= 0 && lead >= lifetime =
            failure loc "refresh-order" "refresh lead must be less than output lifetime"
        | otherwise = pure ()

data OutputState = OutputState !Duty !SampleTime deriving (Eq, Show)
data OutputMemory = OutputMemory { lastDuty :: !Duty, refreshAt :: !SampleTime }
    deriving (Eq, Show)
data Scheduled = Scheduled { scheduledAt :: !SampleTime, scheduledDuty :: !Duty }
    deriving (Eq, Show)

initialOutput :: OutputState
initialOutput = OutputState off epoch

outputMemory :: OutputState -> OutputMemory
outputMemory (OutputState previous refresh) = OutputMemory previous refresh

-- Suppression is observable policy. In particular a small nonzero request can
-- be suppressed while off; a refreshed nonzero output may be emitted unchanged.
-- This schedules data only. Nothing is transmitted and no hardware effects are
-- rolled back by the returned Either.
-- Authorization carries the observation time, so the caller cannot authorize
-- at one time and accidentally schedule that decision as if observed later.
-- The output still uses the configured delay; authorization is not a claim
-- about permission throughout the eventual actuator execution interval.
schedule :: OutputPolicy -> Authorization -> OutputState
    -> Either Fault (Maybe Scheduled, OutputState)
schedule (OutputPolicy limit delay lifetime lead fraction inhibition) authorization@(Authorization now decision) state@(OutputState previous refresh)
    | dutyFraction requested > maximumPower limit = Left DemandExceedsLimit
    | not forceZero && (now < refresh || previous == off)
      && abs (dutyFraction requested - dutyFraction previous) < maximumPower limit * fraction = Right (Nothing, state)
    | otherwise = do
        at <- maybe (Left NumericalOverflow) Right (sampleTime (timeSeconds now + delay))
        next <- maybe (Left NumericalOverflow) Right (sampleTime (timeSeconds at + lifetime - lead))
        pure (Just (Scheduled at requested), OutputState requested next)
  where
    requested = authorizedDuty authorization
    forceZero = inhibition == EmitInhibited && decision == Inhibited && previous /= off
