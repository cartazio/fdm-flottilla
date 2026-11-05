-- Provisional Euclidean XYZ junction constraints. Author: Carter Schonwald
-- Kinematic admission and extra-axis rules supply limits at this boundary.
module Fleetholm.Motion.Junction
    ( Vector3 (..), Spec (..), Problem (..), Segment, segment, segmentLength, unitDirection
    , limitSegment, segmentSpeed, segmentAcceleration, cruiseAcceleration
    , Joined, segmentOf, constraintsOf, joinSegment
    ) where

import Fleetholm.Mechanics
import Fleetholm.Vector (Vector3 (..))
import Fleetholm.Motion.Window qualified as W
import Data.List.NonEmpty (NonEmpty (..))

data Spec = Spec
    { displacement :: !(Vector3 (Quantity Length Double))
    , speedLimit :: !(Quantity Speed Double)
    , accelerationLimit :: !(Quantity Acceleration Double)
    , junctionDeviation :: !(Quantity Length Double)
    , minimumCruiseRatio :: !Double
    } deriving (Eq, Show)

data Problem = InvalidDisplacement | InvalidSpeedLimit | InvalidAccelerationLimit
    | InvalidJunctionDeviation | InvalidCruiseRatio | NonPositiveLength | UnrepresentableLength
    | InvalidAdditionalLimit Int | InvalidDerivedConstraint W.ConstraintProblem
    deriving (Eq, Show)

data Segment = Segment
    { specification :: !Spec, segmentLengthValue :: !(Quantity Length Double)
    , unitDirectionValue :: !(Vector3 Double)
    , cruiseAccelerationValue :: !(Quantity Acceleration Double)
    } deriving (Eq, Show)

segmentLength :: Segment -> Quantity Length Double
segmentLength = segmentLengthValue

unitDirection :: Segment -> Vector3 Double
unitDirection = unitDirectionValue

cruiseAcceleration :: Segment -> Quantity Acceleration Double
cruiseAcceleration = cruiseAccelerationValue

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

segment :: Spec -> Either (NonEmpty Problem) Segment
segment spec = case problems of
    p:ps -> Left (p :| ps)
    [] | not (finite distance) -> Left (UnrepresentableLength :| [])
       | distance <= 0 -> Left (NonPositiveLength :| [])
       | otherwise -> Right (Segment spec (millimetres distance) ((* (1/distance)) <$> components)
            (scale (1-cruiseRatio) (accelerationLimit spec)))
  where
    components@(Vector3 x y z) = inMillimetres <$> displacement spec
    distance = sqrt (x*x+y*y+z*z)
    v = inMillimetresPerSecond (speedLimit spec)
    a = inMillimetresPerSecondSquared (accelerationLimit spec)
    jd = inMillimetres (junctionDeviation spec)
    cruiseRatio = minimumCruiseRatio spec
    problems = [InvalidDisplacement | not (all finite components)]
        ++ [InvalidSpeedLimit | not (finite v && v > 0)]
        ++ [InvalidAccelerationLimit | not (finite a && a > 0)]
        ++ [InvalidJunctionDeviation | not (finite jd && jd >= 0)]
        ++ [InvalidCruiseRatio | not (finite cruiseRatio && cruiseRatio >= 0 && cruiseRatio < 1)]

segmentSpeed :: Segment -> Quantity Speed Double
segmentSpeed = speedLimit . specification

segmentAcceleration :: Segment -> Quantity Acceleration Double
segmentAcceleration = accelerationLimit . specification

-- Independent physical limits intersect the original physical and auxiliary
-- ceilings. Reapplying the original cruise ratio to the reduced acceleration
-- would incorrectly tighten the auxiliary ceiling a second time.
limitSegment :: Quantity Speed Double -> Quantity Acceleration Double -> Segment
    -> Either (NonEmpty Problem) Segment
limitSegment speed acceleration movement = case faults of
    p:ps -> Left (p :| ps)
    [] -> Right movement
        { specification = old { speedLimit = min speed (speedLimit old), accelerationLimit = clipped }
        , cruiseAccelerationValue = min clipped (cruiseAcceleration movement) }
  where
    old = specification movement
    clipped = min acceleration (accelerationLimit old)
    v = inMillimetresPerSecond speed
    a = inMillimetresPerSecondSquared acceleration
    faults = [InvalidSpeedLimit | not (finite v && v > 0)]
        ++ [InvalidAccelerationLimit | not (finite a && a > 0)]

data Joined = Joined !Segment !W.Constraints deriving (Eq, Show)

segmentOf :: Joined -> Segment
segmentOf (Joined s _) = s

constraintsOf :: Joined -> W.Constraints
constraintsOf (Joined _ c) = c

-- Nothing starts a new pending chain at rest. Just predecessor carries this
-- chain's forward reachability information. Runtime ownership decides which
-- pending predecessor exists; this function never infers it from a clock.
joinSegment :: Maybe Joined -> [Quantity SquaredSpeed Double] -> Segment
    -> Either (NonEmpty Problem) Joined
joinSegment previous additional movement = case badAdditional of
    p:ps -> Left (p :| ps)
    [] -> case W.constraints result of
        Left faults -> Left (InvalidDerivedConstraint <$> faults)
        Right limits -> Right (Joined movement limits)
  where
    badAdditional = [InvalidAdditionalLimit i | (i,bound) <- zip [0..] additional,
        let x = inSquareMillimetresPerSquareSecond bound, not (finite x && x >= 0)]
    policy = specification movement
    acceleration = accelerationLimit policy
    budget = brakingBudget acceleration (segmentLength movement)
    cruiseBudget = brakingBudget (cruiseAcceleration movement) (segmentLength movement)
    peak = squareSpeed (speedLimit policy)
    zero = squareMillimetresPerSquareSecond 0
    result = case previous of
        Nothing -> W.Spec zero peak budget zero cruiseBudget
        Just before ->
            let old = W.inspectConstraints (constraintsOf before)
                beforeMove = segmentOf before
                geometric = cornerBounds beforeMove movement (W.accelerationBudget old) budget
                entry = minimum ([peak,W.peakLimit old,add (W.entryLimit old) (W.accelerationBudget old)]
                    ++ additional ++ geometric)
                cruiseEntry = min entry (add (W.cruiseEntryLimit old) (W.cruiseBudget old))
            in W.Spec entry peak budget cruiseEntry cruiseBudget

-- Dimensionless half-angle factors scale L*a (squared speed). Both adjacent
-- segments constrain the corner; the contact point is limited to mid-segment.
cornerBounds :: Segment -> Segment -> Quantity SquaredSpeed Double -> Quantity SquaredSpeed Double
    -> [Quantity SquaredSpeed Double]
cornerBounds before after beforeBudget afterBudget
    | oneMinusSin > 0 && cosHalf > 0 =
        [ deviationBound before, deviationBound after
        , scale quarterTan beforeBudget, scale quarterTan afterBudget ]
    | otherwise = []
  where
    Vector3 x y z = unitDirection before
    Vector3 u v w = unitDirection after
    cosine = negate (x*u+y*v+z*w)
    sinHalf = sqrt (max (0.5*(1-cosine)) 0)
    cosHalf = sqrt (max (0.5*(1+cosine)) 0)
    oneMinusSin = 1-sinHalf
    radiusFactor = sinHalf / oneMinusSin
    quarterTan = 0.25*sinHalf/cosHalf
    deviationBound movement =
        let policy = specification movement
        in scale (0.5*radiusFactor) (brakingBudget (accelerationLimit policy) (junctionDeviation policy))
