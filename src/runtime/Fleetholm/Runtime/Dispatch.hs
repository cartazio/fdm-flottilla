{-# LANGUAGE RoleAnnotations #-}
-- Conditional robust host-send windows. Author: Carter Schonwald
module Fleetholm.Runtime.Dispatch
    ( Latency, latency, minimumLatency, maximumLatency, Problem (..)
    , Meaning (..), Boundary (..), Window, earliest, latest, upperBoundary, contains
    , Conflict (..), dispatch, notBefore, intersect, shift
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as B
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Mechanics
import Data.List.NonEmpty (NonEmpty (..))

-- End-to-end host initiation to device command-processing delay, in seconds.
-- Construction checks interval shape, not whether an actual channel satisfies it.
data Latency = Latency !(Quantity Time Rational) !(Quantity Time Rational) deriving (Eq, Show)
data Problem = NegativeLatency | ReversedLatency deriving (Eq, Show)

latency :: Quantity Time Rational -> Quantity Time Rational -> Either (NonEmpty Problem) Latency
latency lo hi = case [NegativeLatency | lo < seconds 0 || hi < seconds 0] ++ [ReversedLatency | lo > hi] of
    [] -> Right (Latency lo hi)
    p:ps -> Left (p :| ps)

minimumLatency, maximumLatency :: Latency -> Quantity Time Rational
minimumLatency (Latency lo _) = lo
maximumLatency (Latency _ hi) = hi

-- Sequential stage bounds add even when delays are correlated. The resulting
-- enclosure can be conservative; no independence assumption is introduced.
instance Semigroup Latency where
    Latency a b <> Latency c d = Latency (add a c) (add b d)
instance Monoid Latency where
    mempty = Latency (seconds 0) (seconds 0)

data Meaning = ContinuousCoordinate | FloorCounter deriving (Eq, Show)
data Boundary = Inclusive | Exclusive deriving (Eq, Show)

type role Window nominal
data Window device = Window !(C.Instant C.Host) !(C.Instant C.Host) !Boundary deriving (Eq, Show)

earliest, latest :: Window device -> C.Instant C.Host
earliest (Window lo _ _) = lo
latest (Window _ hi _) = hi
upperBoundary :: Window device -> Boundary
upperBoundary (Window _ _ boundary) = boundary

contains :: C.Instant C.Host -> Window device -> Bool
contains t (Window lo hi boundary) = t >= lo && case boundary of Inclusive -> t <= hi; Exclusive -> t < hi

data Conflict = EmptySendInterval
    { requiredSend :: !(C.Instant C.Host)
    , permittedSend :: !(C.Instant C.Host)
    , permittedBoundary :: !Boundary
    } deriving (Eq, Show)

makeWindow :: C.Instant C.Host -> C.Instant C.Host -> Boundary -> Either Conflict (Window device)
makeWindow lo hi boundary
    | lo < hi || lo == hi && boundary == Inclusive = Right (Window lo hi boundary)
    | otherwise = Left (EmptySendInterval lo hi boundary)

-- Universal quantification over the entire clock envelope and latency interval.
-- For c(t)=b+r*(t-anchor), r>0, arrival at send+delay must satisfy the target.
-- The lower send bound uses the LATEST lower-target crossing and MINIMUM delay;
-- the upper send bound uses the EARLIEST upper-target crossing and MAXIMUM delay.
-- These remain conditional on the clock/delay assumptions supplied by the caller.
dispatch :: Meaning -> B.Envelope device -> Latency -> D.Window device -> Either Conflict (Window device)
dispatch meaning clocks delays target = makeWindow lo hi boundary
  where
    lowerTarget = C.tickPosition (fromInteger (C.tickCount (D.earliest target)))
    (upperTarget,boundary) = case meaning of
        ContinuousCoordinate -> (C.tickPosition (fromInteger (C.tickCount (D.latest target))),Inclusive)
        FloorCounter -> (C.tickPosition (fromInteger (C.tickCount (D.latest target)+1)),Exclusive)
    lo = C.after (scale (-1) (minimumLatency delays)) (B.latestTime (B.timeAt clocks lowerTarget))
    hi = C.after (scale (-1) (maximumLatency delays)) (B.earliestTime (B.timeAt clocks upperTarget))

-- Availability of the host (including "now") is a separate lower constraint.
notBefore :: C.Instant C.Host -> Window device -> Either Conflict (Window device)
notBefore available (Window lo hi boundary) = makeWindow (max available lo) hi boundary

-- Translation preserves endpoint openness and nonemptiness.
shift :: Quantity Time Rational -> Window device -> Window device
shift duration (Window lo hi boundary) = Window (C.after duration lo) (C.after duration hi) boundary

intersect :: Window device -> Window device -> Either Conflict (Window device)
intersect (Window alo ahi ab) (Window blo bhi bb) = makeWindow (max alo blo) upper boundary
  where
    upper = min ahi bhi
    boundary | ahi < bhi = ab
             | bhi < ahi = bb
             | ab == Exclusive || bb == Exclusive = Exclusive
             | otherwise = Inclusive
