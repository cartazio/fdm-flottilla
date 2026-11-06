-- Local kinematic retiming constraints, not a whole-path admission proof.
-- Author: Carter Schonwald
module Fleetholm.Reference.JointLimits
    ( Limits (..), Joint (..), Field (..), Problem (..), Bound (..)
    , Range, rangeBounds, allows, atRate
    ) where

import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Fleetholm.Mechanics
import Fleetholm.Reference.Differentiation qualified as D
import Fleetholm.Reference.TimeLaw qualified as T

-- Symmetric speed/acceleration magnitudes. Zero is meaningful for a locked
-- coordinate; finite nonnegative values are checked by atRate.
data Limits speed acceleration = Limits
    { maximumSpeed :: !(Quantity speed Double)
    , maximumAcceleration :: !(Quantity acceleration Double)
    } deriving (Eq, Show)

data Joint key
    = Linear key (Limits Speed Acceleration) (D.Jet (Quantity Length Double))
    | Rotary key (Limits AngularSpeed AngularAcceleration) (D.Jet (Quantity PlaneAngle Double))
    deriving (Eq, Show)

data Field = FirstDerivative | SecondDerivative | MaximumSpeed | MaximumAcceleration deriving (Eq, Show)
data Bound key = Bound { boundJoint :: !key, boundValue :: !T.ProgressAcceleration } deriving (Eq, Show)
data Problem key
    = NonFiniteProgressRate
    | InvalidJointInput key Field Double
    | UnrepresentableArithmetic key
    | LinearSpeedExceeded key (Quantity Speed Double) (Quantity Speed Double)
    | RotarySpeedExceeded key (Quantity AngularSpeed Double) (Quantity AngularSpeed Double)
    | LinearCurvatureExceeded key (Quantity Acceleration Double) (Quantity Acceleration Double)
    | RotaryCurvatureExceeded key (Quantity AngularAcceleration Double) (Quantity AngularAcceleration Double)
    | NoCommonAcceleration (Bound key) (Bound key)
    deriving (Eq, Show)

-- Unbounded is mathematical absence of a constraint, not a large sentinel.
-- Constructors are private: the public result never has inverted endpoints.
data Range key = Unbounded | Interval (Bound key) (Bound key) deriving (Eq, Show)
rangeBounds :: Range key -> Maybe (Bound key, Bound key)
rangeBounds Unbounded = Nothing
rangeBounds (Interval lower upper) = Just (lower,upper)

allows :: T.ProgressAcceleration -> Range key -> Bool
allows acceleration range = finite value && case range of
    Unbounded -> True
    Interval lower upper -> number lower <= value && value <= number upper
  where value = T.inPerSecondSquared acceleration

-- Query a single path sample and a proposed progress rate. Position/travel
-- bounds, jerk, dynamics, and behavior between samples are not checked here.
-- Invalid global rate prevents evaluation; otherwise joint errors accumulate.
atRate :: T.ProgressRate -> NonEmpty (Joint key) -> Either (NonEmpty (Problem key)) (Range key)
atRate rate joints
    | not (finite speed) = Left (NonFiniteProgressRate :| [])
    | otherwise = case NE.nonEmpty errors of
        Just problems -> Left problems
        Nothing -> Right combined
  where
    speed = T.inPerSecond rate
    (failures,ranges) = partitionEithers (jointRange speed <$> NE.toList joints)
    combined = foldl' intersect Unbounded ranges
    errors = concatMap NE.toList failures ++ case combined of
        Interval lower upper | number lower > number upper -> [NoCommonAcceleration lower upper]
        _ -> []

jointRange :: Double -> Joint key -> Either (NonEmpty (Problem key)) (Range key)
jointRange rate (Linear key limits derivatives) = solve key rate
    Constraint
        { speedLimit = inMillimetresPerSecond (maximumSpeed limits)
        , accelerationLimit = inMillimetresPerSecondSquared (maximumAcceleration limits)
        , firstDerivative = inMillimetres (D.first derivatives)
        , secondDerivative = inMillimetres (D.second derivatives) }
    (\actual bound -> LinearSpeedExceeded key (millimetresPerSecond actual) (millimetresPerSecond bound))
    (\actual bound -> LinearCurvatureExceeded key (millimetresPerSecondSquared actual) (millimetresPerSecondSquared bound))
jointRange rate (Rotary key limits derivatives) = solve key rate
    Constraint
        { speedLimit = inRadiansPerSecond (maximumSpeed limits)
        , accelerationLimit = inRadiansPerSecondSquared (maximumAcceleration limits)
        , firstDerivative = inRadians (D.first derivatives)
        , secondDerivative = inRadians (D.second derivatives) }
    (\actual bound -> RotarySpeedExceeded key (radiansPerSecond actual) (radiansPerSecond bound))
    (\actual bound -> RotaryCurvatureExceeded key (radiansPerSecondSquared actual) (radiansPerSecondSquared bound))

-- Units cancel only within each joint's inequality. No metric combines
-- lengths and angles. For d1 /= 0, solve -a <= d1*sddot + d2*sdot^2 <= a.
data Constraint = Constraint
    { speedLimit :: !Double, accelerationLimit :: !Double
    , firstDerivative :: !Double, secondDerivative :: !Double }

solve :: key -> Double -> Constraint
      -> (Double -> Double -> Problem key) -> (Double -> Double -> Problem key)
      -> Either (NonEmpty (Problem key)) (Range key)
solve key rate Constraint { speedLimit, accelerationLimit, firstDerivative = d1, secondDerivative = d2 }
    speedError curvatureError =
    case NE.nonEmpty invalid of
        Just problems -> Left problems
        Nothing
            | not (finite velocity && finite curvature) -> Left (UnrepresentableArithmetic key :| [])
            | Just problems <- NE.nonEmpty violations -> Left problems
            | d1 == 0 -> Right Unbounded
            | not (finite endpointA && finite endpointB) -> Left (UnrepresentableArithmetic key :| [])
            | otherwise -> Right (Interval (bound (min endpointA endpointB)) (bound (max endpointA endpointB)))
  where
    invalid = [InvalidJointInput key field value |
        (field,value,valid) <- [(FirstDerivative,d1,finite d1),(SecondDerivative,d2,finite d2),
            (MaximumSpeed,speedLimit,finite speedLimit && speedLimit >= 0),
            (MaximumAcceleration,accelerationLimit,finite accelerationLimit && accelerationLimit >= 0)], not valid]
    velocity = abs (d1*rate)
    curvature = d2*rate*rate
    violations = [speedError velocity speedLimit | velocity > speedLimit]
        ++ [curvatureError curvature accelerationLimit | d1 == 0 && abs curvature > accelerationLimit]
    endpointA = (-accelerationLimit-curvature)/d1
    endpointB = (accelerationLimit-curvature)/d1
    bound = Bound key . T.perSecondSquared

intersect :: Range key -> Range key -> Range key
intersect Unbounded other = other
intersect other Unbounded = other
intersect (Interval lower upper) (Interval lower' upper') = Interval
    (if number lower >= number lower' then lower else lower')
    (if number upper <= number upper' then upper else upper')

number :: Bound key -> Double
number = T.inPerSecondSquared . boundValue
finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)
