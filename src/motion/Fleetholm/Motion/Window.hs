-- Provisional pure lookahead selection, including minimum-cruise-ratio bounds.
-- Author: Carter Schonwald
-- Geometry supplies the constraints. This pass owns no queue or runtime clock.
module Fleetholm.Motion.Window
    ( Spec (..), Constraints, ConstraintProblem (..), constraints, inspectConstraints
    , FlushMode (..), AnalysisProblem (..), Choice (..), Batch (..), select
    ) where

import Fleetholm.Mechanics
import Control.Monad (foldM)
import Data.List.NonEmpty (NonEmpty (..))

type Bound = Quantity SquaredSpeed Double

data Spec = Spec
    { entryLimit :: !Bound, peakLimit :: !Bound, accelerationBudget :: !Bound
    , cruiseEntryLimit :: !Bound, cruiseBudget :: !Bound
    } deriving (Eq, Show)
newtype Constraints = Constraints Spec deriving (Eq, Show)

inspectConstraints :: Constraints -> Spec
inspectConstraints (Constraints spec) = spec

data ConstraintProblem
    = InvalidEntryLimit | InvalidPeakLimit | InvalidAccelerationBudget
    | InvalidCruiseEntryLimit | InvalidCruiseBudget
    | EntryExceedsPeak | CruiseEntryExceedsEntry | CruiseBudgetExceedsAcceleration
    deriving (Eq, Show)

finite :: Bound -> Bool
finite x = let value = inSquareMillimetresPerSquareSecond x
           in not (isNaN value || isInfinite value)

zero :: Bound
zero = squareMillimetresPerSquareSecond 0

constraints :: Spec -> Either (NonEmpty ConstraintProblem) Constraints
constraints spec = case basic of
    p:ps -> Left (p :| ps)
    [] -> case dependent of
        p:ps -> Left (p :| ps)
        [] -> Right (Constraints spec)
  where
    nonnegative x = finite x && x >= zero
    positive x = finite x && x > zero
    basic = [InvalidEntryLimit | not (nonnegative (entryLimit spec))]
        ++ [InvalidPeakLimit | not (positive (peakLimit spec))]
        ++ [InvalidAccelerationBudget | not (positive (accelerationBudget spec))]
        ++ [InvalidCruiseEntryLimit | not (nonnegative (cruiseEntryLimit spec))]
        ++ [InvalidCruiseBudget | not (positive (cruiseBudget spec))]
    dependent = [EntryExceedsPeak | entryLimit spec > peakLimit spec]
        ++ [CruiseEntryExceedsEntry | cruiseEntryLimit spec > entryLimit spec]
        ++ [CruiseBudgetExceedsAcceleration | cruiseBudget spec > accelerationBudget spec]

data FlushMode = Lazy | Drain deriving (Eq, Show)
data AnalysisProblem = ArithmeticOverflow | NonPositiveSelectedPeak deriving (Eq, Show)
data Choice a = Choice
    { payload :: a, entrySquared :: !Bound, peakSquared :: !Bound, exitSquared :: !Bound
    } deriving (Eq, Show, Functor)
data Batch a = Batch
    { released :: [Choice a], retained :: [(a,Constraints)] }
    deriving (Eq, Show)

-- Backward annotations expose whether a peak is independently selected or
-- must inherit a preceding peak. They are compiler facts, not mutable Moves.
data Annotation a = Annotation a !Bound !(Maybe Bound) !Bound
data Backward a = Backward
    { nextEntry :: !Bound, nextCruiseEntry :: !Bound, regionPeak :: !Bound
    , unresolvedCount :: !Int, releaseCount :: !(Maybe Int)
    , annotations :: [Annotation a]
    }

select :: FlushMode -> [(a,Constraints)] -> Either AnalysisProblem (Batch a)
select mode input = do
    let cut = case mode of Drain -> Just (length input); Lazy -> Nothing
        initial = Backward zero zero zero 0 cut []
    result <- foldM propagate initial (reverse (zip [0..] input))
    let count = maybe 0 id (releaseCount result)
    output <- choose zero (take count (annotations result))
    pure (Batch output (drop count input))

propagate :: Backward a -> (Int,(a,Constraints)) -> Either AnalysisProblem (Backward a)
propagate suffix (index,(value,Constraints spec))
    | not (all finite [reachable,cruiseReachable,cruiseAdvance,peak,unclampedPeak]) =
        Left ArithmeticOverflow
    | otherwise = Right (Backward start cruiseStart peak pending' cut
        (Annotation value start selected (nextEntry suffix) : annotations suffix))
  where
    reachable = add (nextEntry suffix) (accelerationBudget spec)
    start = min (entryLimit spec) reachable
    cruiseReachable = add (nextCruiseEntry suffix) (cruiseBudget spec)
    cruiseStart = min (cruiseEntryLimit spec) cruiseReachable
    pending = unresolvedCount suffix + 1
    anchored = cruiseStart < cruiseReachable
    cruiseAdvance = add cruiseStart (cruiseBudget spec)
    establishesPeak = anchored && (cruiseAdvance > nextCruiseEntry suffix || pending > 1)
    peak = if establishesPeak then scale 0.5 (add cruiseStart cruiseReachable) else regionPeak suffix
    cut = case releaseCount suffix of
        Nothing | establishesPeak && regionPeak suffix > zero -> Just (index + pending)
        old -> old
    unclampedPeak = scale 0.5 (add start reachable)
    selected = if anchored then Just (min unclampedPeak (min (peakLimit spec) peak)) else Nothing
    pending' = if anchored then 0 else pending

choose :: Bound -> [Annotation a] -> Either AnalysisProblem [Choice a]
choose _ [] = Right []
choose previous (Annotation value start selected end : rest)
    | peak <= zero = Left NonPositiveSelectedPeak
    | otherwise = (Choice value (min start peak) peak (min end peak) :) <$> choose peak rest
  where
    peak = maybe (min previous start) id selected
