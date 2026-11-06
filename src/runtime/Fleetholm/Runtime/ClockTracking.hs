{-# LANGUAGE RoleAnnotations #-}
-- Forward reachable ticks under a positive, possibly varying rate band.
-- Author: Carter Schonwald
module Fleetholm.Runtime.ClockTracking
    ( Tracker, begin, anchor, rates, bounds, predict, pastTick, refine, counter, Problem (..) ) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (inSeconds,seconds)
import Fleetholm.Runtime.ClockObservation qualified as O

type role Tracker nominal
data Tracker device = Tracker !(O.RateBand device) !(C.Instant C.Host) !(O.Bounds device) deriving (Eq,Show)
data Problem device = BeforeAnchor !(C.Instant C.Host) !(C.Instant C.Host)
    | Overlapping !(C.Instant C.Host) !(C.Instant C.Host)
    | InvalidObservation !(NonEmpty O.Problem)
    | Inconsistent !(Tracker device) !(O.Observation device)
    | CounterResolution !(C.WireTick device) !(C.TickRange device) !(C.Resolution device)
    deriving (Eq,Show)
anchor :: Tracker device -> C.Instant C.Host
anchor (Tracker _ at _) = at
rates :: Tracker device -> O.RateBand device
rates (Tracker band _ _) = band
bounds :: Tracker device -> O.Bounds device
bounds (Tracker _ _ interval) = interval

-- Assumption: every elapsed interval has an average rate in the supplied band.
-- It need not be one constant slope, and no rate-of-change bound is assumed.
-- State summarizes feasible ticks at the latest observation endpoint. Callers
-- retain the observation log if they need historical provenance or smoothing.
begin :: O.RateBand device -> O.Observation device -> Tracker device
begin band observation = Tracker band (O.latest observation) (range lo hi)
  where
    lo = C.tickCoordinate (O.lower (O.reading observation))
    hi = C.tickCoordinate (O.upper (O.reading observation))
        + C.ticksPerSecond (O.upperRate band) * inSeconds (C.elapsed (O.latest observation) (O.earliest observation))

predict :: Tracker device -> C.Instant C.Host -> Either (Problem device) (O.Bounds device)
predict state at
    | at < anchor state = Left (BeforeAnchor (anchor state) at)
    | otherwise = Right (range lo hi)
  where
    dt = inSeconds (C.elapsed at (anchor state))
    lo = C.tickCoordinate (O.lower (bounds state)) + C.ticksPerSecond (O.lowerRate (rates state)) * dt
    hi = C.tickCoordinate (O.upper (bounds state)) + C.ticksPerSecond (O.upperRate (rates state)) * dt

-- Earliest time at/after the anchor when the integer counter is certainly past
-- the target under this model. Invert the lower reachable clock, using the
-- integer successor because firmware counters are floors. This predicts clock
-- progress, not executed motor steps or physical position. The continuing epoch
-- and rate-band assumptions still apply; a device reset invalidates the result.
pastTick :: Tracker device -> C.Tick device -> C.Instant C.Host
pastTick state target = C.after (seconds (max 0 (distance / slow))) (anchor state)
  where
    distance = fromInteger (C.tickCount target + 1) - C.tickCoordinate (O.lower (bounds state))
    slow = C.ticksPerSecond (O.lowerRate (rates state))

-- Non-overlapping brackets make the current tick interval a sufficient state.
-- At s, admissible x must lie in [A,B] and satisfy x<=u. At e, admissible y
-- satisfies y>=l and x+p<=y<=x+q. Eliminate x to obtain the interval below.
-- The separate A<=u test matters: endpoint overlap alone is insufficient.
refine :: O.Observation device -> Tracker device -> Either (Problem device) (Tracker device)
refine observation state
    | O.earliest observation < anchor state = Left (Overlapping (anchor state) (O.earliest observation))
    | otherwise = do
        start <- predict state (O.earliest observation)
        let a = C.tickCoordinate (O.lower start)
            b = C.tickCoordinate (O.upper start)
            l = C.tickCoordinate (O.lower (O.reading observation))
            u = C.tickCoordinate (O.upper (O.reading observation))
            dt = inSeconds (C.elapsed (O.latest observation) (O.earliest observation))
            lo = max l (a + C.ticksPerSecond (O.lowerRate (rates state)) * dt)
            hi = min b u + C.ticksPerSecond (O.upperRate (rates state)) * dt
        if a > u || lo > hi then Left (Inconsistent state observation)
            else Right (Tracker (rates state) (O.latest observation) (range lo hi))

-- Resolve the wrapped counter against the entire reachable sampling interval.
-- A unique epoch is required; this never guesses a nearest representative.
counter :: C.Instant C.Host -> C.Instant C.Host -> C.WireTick device -> Tracker device
    -> Either (Problem device) (Tracker device)
counter start end word state
    | start < anchor state = Left (Overlapping (anchor state) start)
    | end < start = Left (InvalidObservation (O.ReversedTimes :| []))
    | otherwise = do
        early <- predict state start
        late <- predict state end
        -- Positive rates and ordered times establish this range's ordering.
        possible <- first (const (InvalidObservation (O.ReversedReading :| [])))
            (C.tickRange (C.floorTick (O.lower early)) (C.floorTick (O.upper late)))
        case C.resolve possible word of
            C.Unique tick -> do
                observed <- first InvalidObservation (O.counterObservation start end tick)
                refine observed state
            resolution -> Left (CounterResolution word possible resolution)

range :: Rational -> Rational -> O.Bounds device
range lo hi = O.hull (C.tickPosition lo :| [C.tickPosition hi])
