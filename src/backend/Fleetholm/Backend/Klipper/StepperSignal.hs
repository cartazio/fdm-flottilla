{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional Klipper signal selection, distinct from driver programming.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.StepperSignal
    ( Polarity (..), Driver (..), DriverMode (..), DurationEncoding (..), Reason (..)
    , Selection, select, edge, pulse, driverMode, requestedDuration, durationEncoding, reason
    , Problem (..)
    ) where

import Data.Bifunctor (first)
import Data.Maybe (fromMaybe)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as S
import Fleetholm.Mechanics

data Polarity = ActiveHigh | ActiveLow deriving (Eq,Show)
-- SwitchableDriver means the embedding driver implementation can program
-- either mode. It is a capability declaration, not evidence it has done so.
data Driver = SingleEdgeDriver | SwitchableDriver deriving (Eq,Show)
data DriverMode = SingleEdgeMode | BothEdgeMode deriving (Eq,Show)
data DurationEncoding = TimedPulse | LegacyBothEdgesSentinel deriving (Eq,Show)
data Reason = SingleEdgeRequired | PulseAboveBothEdgeLimit | PulseAboveLegacyLimit
    | FirmwareLacksBothEdges | PreferOptimizedUnstep | BothEdgesSelected deriving (Eq,Show)
data Problem = Dictionary !D.Problem | Pulse !S.Problem deriving (Eq,Show)

-- Keep the request even when legacy firmware uses zero as a mode sentinel.
-- The selected driver mode is derived from the MCU mode, never stored twice.
type role Selection nominal
data Selection device = Selection !S.Edge !(S.PulseTicks device)
    !(Quantity Time Rational) !DurationEncoding !Reason deriving (Eq,Show)
edge :: Selection device -> S.Edge
edge (Selection mode _ _ _ _) = mode
pulse :: Selection device -> S.PulseTicks device
pulse (Selection _ ticks _ _ _) = ticks
requestedDuration :: Selection device -> Quantity Time Rational
requestedDuration (Selection _ _ duration _ _) = duration
durationEncoding :: Selection device -> DurationEncoding
durationEncoding (Selection _ _ _ encoding _) = encoding
reason :: Selection device -> Reason
reason (Selection _ _ _ _ why) = why
driverMode :: Selection device -> DriverMode
driverMode selection = case edge selection of
    S.BothEdges -> BothEdgeMode
    _ -> SingleEdgeMode

-- Reproduce the pinned host's edge-selection predicate on rational nominal
-- durations. This is a compatibility policy, not an electrical timing proof.
-- Rounding is an independent caller choice; firmware selects its own optimized
-- event path from the resulting ticks. Even with RoundUpNominal, oscillator,
-- GPIO, driver setup/hold and the firmware's optimized paths need separate
-- physical analysis. The embedding caller must program driverMode before motion.
select :: D.Dictionary -> S.PulseRounding -> Driver -> Polarity -> Quantity Time Rational
    -> Either Problem (Selection device)
select dictionary rounding driver polarity duration = do
    modern <- capability "STEPPER_STEP_BOTH_EDGE"
    legacy <- capability "STEPPER_BOTH_EDGE"
    unstep <- capability "STEPPER_OPTIMIZED_UNSTEP"
    rate <- first Dictionary (D.clockRate dictionary)
    -- Validate the original request before replacing any wire representation.
    requestedTicks <- first Pulse (S.quantizePulse rounding rate duration)
    let why
            | driver == SingleEdgeDriver = SingleEdgeRequired
            | duration > seconds (500/1000000000) = PulseAboveBothEdgeLimit
            | legacy && duration > seconds (150/1000000000) = PulseAboveLegacyLimit
            | not modern && not legacy = FirmwareLacksBothEdges
            | unstep = PreferOptimizedUnstep
            | otherwise = BothEdgesSelected
        both = why == BothEdgesSelected
        encoding = if both && legacy then LegacyBothEdgesSentinel else TimedPulse
        mode = if both then S.BothEdges else case polarity of ActiveHigh -> S.Rising; ActiveLow -> S.Falling
    ticks <- case encoding of
        TimedPulse -> Right requestedTicks
        LegacyBothEdgesSentinel -> first Pulse (S.quantizePulse rounding rate (seconds 0))
    pure (Selection mode ticks duration encoding why)
  where
    capability name = (/= 0) . fromMaybe 0 <$> first Dictionary (D.wordConstant name dictionary)
