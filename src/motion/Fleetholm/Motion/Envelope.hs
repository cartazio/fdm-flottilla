-- Exact whole-path feasibility alternative. Author: Carter Schonwald
-- This is a candidate policy, not an implicit floating-point tolerance/repair.
module Fleetholm.Motion.Envelope
    ( Segment, segment, Anchors (..), Problem (..), Envelope, reconcile
    , boundaries, resolved, Resolution, entrySquared, exitSquared, trajectory
    , Reductions (..), reductions
    ) where

import Fleetholm.Mechanics
import Fleetholm.Motion.Trajectory qualified as T
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Traversable (mapAccumL)

type Bound = Quantity SquaredSpeed Rational
data Segment = Segment
    { distance :: !(Quantity Length Rational), acceleration :: !(Quantity Acceleration Rational)
    , proposedEntry :: !Bound, proposedPeak :: !Bound, proposedExit :: !Bound }
    deriving (Eq, Show)

data Problem = InvalidDistance | InvalidAcceleration | NegativeEntry | NegativeExit
    | InvalidPeak | EntryAbovePeak | ExitAbovePeak | NegativeEntryAnchor | NegativeExitAnchor
    | CommittedEntryInfeasible | CommittedExitInfeasible | PartitionFailure T.Problem
    deriving (Eq, Show)

segment :: Quantity Length Rational -> Quantity Acceleration Rational -> Bound -> Bound -> Bound
    -> Either (NonEmpty Problem) Segment
segment d a u p w = case faults of
    x:xs -> Left (x :| xs)
    [] -> Right (Segment d a u p w)
  where
    zero = squareMillimetresPerSquareSecond 0
    faults = [InvalidDistance | inMillimetres d <= 0]
        ++ [InvalidAcceleration | inMillimetresPerSecondSquared a <= 0]
        ++ [NegativeEntry | u < zero] ++ [NegativeExit | w < zero]
        ++ [InvalidPeak | p <= zero] ++ [EntryAbovePeak | u > p] ++ [ExitAbovePeak | w > p]

data Anchors = Anchors { fixedEntry :: !(Maybe Bound), fixedExit :: !(Maybe Bound) }
    deriving (Eq, Show)

data Reductions = Reductions
    { entryReduction :: !Bound, peakReduction :: !Bound, exitReduction :: !Bound }
    deriving (Eq, Show)

data Resolution = Resolution !Bound !Bound !T.Plan !Reductions deriving Show

entrySquared, exitSquared :: Resolution -> Bound
entrySquared (Resolution u _ _ _) = u
exitSquared (Resolution _ w _ _) = w

trajectory :: Resolution -> T.Plan
trajectory (Resolution _ _ p _) = p

reductions :: Resolution -> Reductions
reductions (Resolution _ _ _ r) = r

newtype Envelope = Envelope (NonEmpty Resolution) deriving Show

resolved :: Envelope -> NonEmpty Resolution
resolved (Envelope rs) = rs

boundaries :: Envelope -> NonEmpty Bound
boundaries (Envelope rs) = NE.cons (entrySquared (NE.head rs)) (exitSquared <$> rs)

budget :: Segment -> Bound
budget s = brakingBudget (acceleration s) (distance s)

-- Backward sweep carries a future upper bound. Each annotation retains the
-- resulting exit ceiling. Its entry is min(local ceiling, exit + 2*a*d).
backward :: NonEmpty (Segment,Bound) -> Bound -> (Bound, NonEmpty (Segment,Bound))
backward ((s,cap) :| rest) terminal = case rest of
    [] -> (min cap (add terminal (budget s)), (s,terminal) :| [])
    x:xs -> let (next,suffix) = backward (x :| xs) terminal
            in (min cap (add next (budget s)), NE.cons (s,next) suffix)

-- Both sweeps only lower ceilings. For any other feasible vector, backward
-- induction bounds it by the first sweep; forward induction then bounds it by
-- the second. The result is therefore greatest componentwise, not a least-
-- squares fit or an arbitrary epsilon adjustment.
reconcile :: Anchors -> NonEmpty Segment -> Either (NonEmpty Problem) Envelope
reconcile anchors input = case invalid of
    p:ps -> Left (p :| ps)
    [] -> case committed of
        p:ps -> Left (p :| ps)
        [] -> Envelope <$> traverse partition selected
  where
    zero = squareMillimetresPerSquareSecond 0
    invalid = [NegativeEntryAnchor | maybe False (< zero) (fixedEntry anchors)]
        ++ [NegativeExitAnchor | maybe False (< zero) (fixedExit anchors)]
    initial = maybe id min (fixedEntry anchors) (proposedEntry (NE.head input))
    terminal = maybe id min (fixedExit anchors) (proposedExit (NE.last input))
    -- At a shared boundary, intersect both adjacent proposals.
    (_,caps) = mapAccumL (\previous s -> (proposedExit s,(s,min previous (proposedEntry s)))) initial input
    (start,annotations) = backward caps terminal
    forward u (s,cap) = let w = min cap (add u (budget s)) in (w,(s,u,w))
    (end,selected) = mapAccumL forward start annotations
    committed = [CommittedEntryInfeasible | maybe False (/= start) (fixedEntry anchors)]
        ++ [CommittedExitInfeasible | maybe False (/= end) (fixedExit anchors)]
    partition (s,u,w) = do
        request <- first (fmap PartitionFailure)
            (T.request (distance s) u w (proposedPeak s) (acceleration s))
        let plan = T.plan request
        pure (Resolution u w plan (Reductions (difference (proposedEntry s) u)
            (difference (proposedPeak s) (T.peakSquared plan)) (difference (proposedExit s) w)))
