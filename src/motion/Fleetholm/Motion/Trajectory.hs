-- Provisional single-segment trajectory semantics. Author: Carter Schonwald
-- Exact distance partition is a reference choice, not a mandated runtime layout.
module Fleetholm.Motion.Trajectory
    ( Request, Problem (..), request, Plan, plan, Parts (..), phaseLengths, peakSquared
    , Timed, TimingProblem (..), timePlan, phaseDurations, totalTime
    , Phase, phases, phaseStartTime, phaseDuration, phaseStartDistance
    , phaseStartSpeed, phaseAcceleration, Sample (..), sample, samplePhases
    ) where

import Fleetholm.Mechanics
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))

data Request = Request
    { distance :: !(Quantity Length Rational)
    , entry :: !(Quantity SquaredSpeed Rational), exit :: !(Quantity SquaredSpeed Rational)
    , limit :: !(Quantity SquaredSpeed Rational), acceleration :: !(Quantity Acceleration Rational)
    } deriving Show

data Problem = NonPositiveDistance | NegativeEntry | NegativeExit
    | NonPositiveLimit | NonPositiveAcceleration
    | EntryAboveLimit | ExitAboveLimit | UnreachableEndpoints
    deriving (Eq, Show)

-- A segment has positive path length. A zero-length source move is an adapter
-- operation (possibly modal), not a nonempty path segment with invented duration.
-- Squared-speed bounds are the analysis boundary: no irrational square root
-- or rounded velocity is needed between braking analysis and exact partition.
request :: Quantity Length Rational -> Quantity SquaredSpeed Rational -> Quantity SquaredSpeed Rational
    -> Quantity SquaredSpeed Rational -> Quantity Acceleration Rational -> Either (NonEmpty Problem) Request
request d u w cap a = case basic of
    p:ps -> Left (p :| ps)
    [] -> case dependent of
        p:ps -> Left (p :| ps)
        [] -> Right (Request d u w cap a)
  where
    basic = [NonPositiveDistance | inMillimetres d <= 0]
        ++ [NegativeEntry | inSquareMillimetresPerSquareSecond u < 0]
        ++ [NegativeExit | inSquareMillimetresPerSquareSecond w < 0]
        ++ [NonPositiveLimit | inSquareMillimetresPerSquareSecond cap <= 0]
        ++ [NonPositiveAcceleration | inMillimetresPerSecondSquared a <= 0]
    dependent = [EntryAboveLimit | u > cap] ++ [ExitAboveLimit | w > cap]
        ++ [UnreachableEndpoints |
            difference (max u w) (min u w) > brakingBudget a d]

data Parts a = Parts { accelerating :: !a, cruising :: !a, decelerating :: !a }
    deriving (Eq, Show, Functor, Foldable, Traversable)
data Plan = Plan !Request !(Quantity SquaredSpeed Rational) !(Parts (Quantity Length Rational))
    deriving Show

plan :: Request -> Plan
plan r = Plan r peak (Parts up coast down)
  where
    peak = min (limit r) $ scale (1/2) $
        add (brakingBudget (acceleration r) (distance r)) (add (entry r) (exit r))
    up = stoppingDistance (difference peak (entry r)) (acceleration r)
    down = stoppingDistance (difference peak (exit r)) (acceleration r)
    coast = difference (distance r) (add up down)

phaseLengths :: Plan -> Parts (Quantity Length Rational)
phaseLengths (Plan _ _ lengths) = lengths

peakSquared :: Plan -> Quantity SquaredSpeed Rational
peakSquared (Plan _ peak _) = peak

data TimingProblem = UnrepresentableTiming deriving (Eq, Show)
data Timed = Timed
    { timedDistance :: !(Quantity Length Double)
    , timedEntry :: !(Quantity Speed Double), timedExit :: !(Quantity Speed Double)
    , timedPeak :: !(Quantity Speed Double), timedAcceleration :: !(Quantity Acceleration Double)
    , timedLengths :: !(Parts (Quantity Length Double))
    , timedDurations :: !(Parts (Quantity Time Double))
    } deriving Show

phaseDurations :: Timed -> Parts (Quantity Time Double)
phaseDurations = timedDurations

timePlan :: Plan -> Either TimingProblem Timed
timePlan (Plan r peak lengths) = maybe (Left UnrepresentableTiming) Right $ do
    d <- approximate (distance r)
    u <- rootSpeed <$> approximate (entry r)
    w <- rootSpeed <$> approximate (exit r)
    p <- rootSpeed <$> approximate peak
    a <- approximate (acceleration r)
    lens@(Parts up coast down) <- traverse approximate lengths
    let ramp length' start end
            | length' == millimetres 0 = seconds 0
            | otherwise = travelTime (scale 2 length') (add start end)
        times = Parts (ramp up u p) (travelTime coast p) (ramp down p w)
        result = Timed d u w p a lens times
        finite x = not (isNaN x || isInfinite x)
    if inMillimetres d > 0 && inMillimetresPerSecond p > 0 && inMillimetresPerSecondSquared a > 0
        && all (\t -> finite (inSeconds t) && inSeconds t >= 0) times
        && finite (inSeconds (totalTime result)) && totalTime result > seconds 0
        then Just result else Nothing

totalTime :: Timed -> Quantity Time Double
totalTime profile = let Parts a c d = phaseDurations profile in add (add a c) d

-- A phase is an emitted trajectory fragment with local time, not a runtime task.
data Phase = Phase !(Quantity Time Double) !(Quantity Time Double)
    !(Quantity Length Double) !(Quantity Speed Double) !(Quantity Acceleration Double)
    deriving (Eq, Show)

phaseStartTime, phaseDuration :: Phase -> Quantity Time Double
phaseStartTime (Phase t _ _ _ _) = t
phaseDuration (Phase _ dt _ _ _) = dt

phaseStartDistance :: Phase -> Quantity Length Double
phaseStartDistance (Phase _ _ d _ _) = d

phaseStartSpeed :: Phase -> Quantity Speed Double
phaseStartSpeed (Phase _ _ _ v _) = v

phaseAcceleration :: Phase -> Quantity Acceleration Double
phaseAcceleration (Phase _ _ _ _ a) = a

phases :: Timed -> [Phase]
phases profile = filter ((> seconds 0) . phaseDuration)
    [ Phase (seconds 0) ta (millimetres 0) (timedEntry profile) a
    , Phase ta tc up (timedPeak profile) (millimetresPerSecondSquared 0)
    , Phase (add ta tc) td (add up coast) (timedPeak profile) (scale (-1) a)
    ]
  where
    Parts ta tc td = phaseDurations profile
    Parts up coast _ = timedLengths profile
    a = timedAcceleration profile

data Sample = Sample
    { pathDistance :: !(Quantity Length Double), pathSpeed :: !(Quantity Speed Double) }
    deriving (Eq, Show)

inDomain :: Timed -> Quantity Time Double -> Bool
inDomain profile t = t >= seconds 0 && t <= totalTime profile
    && not (isNaN (inSeconds t) || isInfinite (inSeconds t))

endSample :: Timed -> Sample
endSample profile = Sample (timedDistance profile) (timedExit profile)

-- Endpoints are explicit boundary observations. Interior samples use quadratic
-- evaluation, with right-hand phase selection at an internal boundary.
sample :: Timed -> Quantity Time Double -> Maybe Sample
sample profile t
    | not (inDomain profile t) = Nothing
    | t == totalTime profile = Just (endSample profile)
    | t < ta = Just (at (millimetres 0) (timedEntry profile) a t)
    | t < add ta tc = Just (at up (timedPeak profile) (millimetresPerSecondSquared 0) (difference t ta))
    | otherwise = Just (at (add up coast) (timedPeak profile) (scale (-1) a) (difference t (add ta tc)))
  where
    Parts ta tc _ = phaseDurations profile
    Parts up coast _ = timedLengths profile
    a = timedAcceleration profile
    at origin speed accel time = Sample (add origin (acceleratedDistance speed accel time)) (advanceSpeed speed accel time)

-- Alternative denotation through the explicit phase sequence.
samplePhases :: Timed -> Quantity Time Double -> Maybe Sample
samplePhases profile t
    | not (inDomain profile t) = Nothing
    | t == totalTime profile = Just (endSample profile)
    | otherwise = do
        phase <- find (\p -> t >= phaseStartTime p && t < add (phaseStartTime p) (phaseDuration p)) (phases profile)
        let local = difference t (phaseStartTime phase)
            d = acceleratedDistance (phaseStartSpeed phase) (phaseAcceleration phase) local
            v = advanceSpeed (phaseStartSpeed phase) (phaseAcceleration phase) local
        pure (Sample (add (phaseStartDistance phase) d) v)
