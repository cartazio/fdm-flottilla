-- Provisional Cartesian-space machine admission and actuator maps.
-- Author: Carter Schonwald
module Fleetholm.Motion.Machine
    ( Axis (..), Transform (..), ToolPosition (..), ActuatorPosition (..)
    , toActuators, fromActuators, actuatorComponents, Interval, interval, Machine, machine, transformOf
    , intervalBounds, workspace, verticalLimits
    , Knowledge, unknown, establish, forget, isReferenced
    , Limits (..), Problem (..), admit
    ) where

import Fleetholm.Mechanics
import Fleetholm.Vector
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))

data Axis = X | Y | Z deriving (Eq, Ord, Show, Enum, Bounded)
data Transform = Cartesian | CoreXY deriving (Eq, Show)
newtype ToolPosition a = ToolPosition (Vector3 (Quantity Length a)) deriving (Eq, Show)
newtype ActuatorPosition a = ActuatorPosition (Vector3 (Quantity Length a)) deriving (Eq, Show)

-- Algebraic maps in distance coordinates, before rotation-distance/step-count
-- conversion. Numeric admissibility is separate from this scalar-polymorphic map.
toActuators :: Num a => Transform -> ToolPosition a -> ActuatorPosition a
toActuators transform (ToolPosition p) = ActuatorPosition (actuatorComponents transform p)

-- The same linear map acts on displacement, velocity and acceleration.
actuatorComponents :: Num a => Transform -> Vector3 (Quantity d a) -> Vector3 (Quantity d a)
actuatorComponents Cartesian p = p
actuatorComponents CoreXY (Vector3 x y z) = Vector3 (add x y) (difference x y) z

fromActuators :: Fractional a => Transform -> ActuatorPosition a -> ToolPosition a
fromActuators Cartesian (ActuatorPosition p) = ToolPosition p
fromActuators CoreXY (ActuatorPosition (Vector3 a b z)) = ToolPosition (Vector3 (scale 0.5 (add a b)) (scale 0.5 (difference a b)) z)

data Interval = Interval !(Quantity Length Double) !(Quantity Length Double) deriving (Eq, Show)

intervalBounds :: Interval -> (Quantity Length Double,Quantity Length Double)
intervalBounds (Interval lo hi) = (lo,hi)
data Problem = InvalidLowerBound | InvalidUpperBound | ReversedInterval
    | InvalidZSpeed | InvalidZAcceleration | InvalidPosition Axis | UnrepresentableDisplacement
    | MustReference Axis | OutsideBounds Axis | UnrepresentableLimits
    deriving (Eq, Show)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

positive :: Double -> Bool
positive x = finite x && x > 0

interval :: Quantity Length Double -> Quantity Length Double -> Either (NonEmpty Problem) Interval
interval low high = case faults of
    p:ps -> Left (p :| ps)
    [] | low > high -> Left (ReversedInterval :| [])
       | otherwise -> Right (Interval low high)
  where
    faults = [InvalidLowerBound | not (finite (inMillimetres low))]
        ++ [InvalidUpperBound | not (finite (inMillimetres high))]

data Machine = Machine
    { machineTransform :: !Transform, ranges :: !(Vector3 Interval)
    , zSpeed :: !(Quantity Speed Double), zAcceleration :: !(Quantity Acceleration Double) }
    deriving (Eq, Show)

transformOf :: Machine -> Transform
transformOf = machineTransform

workspace :: Machine -> Vector3 Interval
workspace = ranges

verticalLimits :: Machine -> Limits
verticalLimits model = Limits (zSpeed model) (zAcceleration model)

machine :: Transform -> Vector3 Interval -> Quantity Speed Double -> Quantity Acceleration Double
    -> Either (NonEmpty Problem) Machine
machine transform bounds speed acceleration = case faults of
    p:ps -> Left (p :| ps)
    [] -> Right (Machine transform bounds speed acceleration)
  where
    faults = [InvalidZSpeed | not (positive (inMillimetresPerSecond speed))]
        ++ [InvalidZAcceleration | not (positive (inMillimetresPerSecondSquared acceleration))]

-- A caller-supplied knowledge state, not a claim that this module performed
-- homing. Configured intervals are never used as unknown-position sentinels.
newtype Knowledge = Knowledge (Vector3 Bool) deriving (Eq, Show)

unknown :: Knowledge
unknown = Knowledge (Vector3 False False False)

isReferenced :: Axis -> Knowledge -> Bool
isReferenced axis (Knowledge (Vector3 x y z)) = case axis of X -> x; Y -> y; Z -> z

change :: Bool -> [Axis] -> Knowledge -> Knowledge
change value axes knowledge = Knowledge (Vector3 (at X) (at Y) (at Z))
  where at axis = if axis `elem` axes then value else isReferenced axis knowledge

establish :: [Axis] -> Knowledge -> Knowledge
establish = change True

forget :: [Axis] -> Knowledge -> Knowledge
forget = change False

data Limits = Limits !(Quantity Speed Double) !(Quantity Acceleration Double) deriving (Eq, Show)

-- Admission of moving coordinates matches the inspected host surface:
-- require reference knowledge, then check the destination's configured range.
-- An unmoved coordinate is not evidence of its known physical position.
-- This is not whole-segment containment, collision avoidance, or homing itself.
admit :: Machine -> Knowledge -> ToolPosition Double -> ToolPosition Double
    -> Either (NonEmpty Problem) (Maybe Limits)
admit model knowledge (ToolPosition start) (ToolPosition end) = case malformed of
    p:ps -> Left (p :| ps)
    [] | not (all finite deltas) -> Left (UnrepresentableDisplacement :| [])
       | otherwise -> case faults of
            p:ps -> Left (p :| ps)
            [] | dz == 0 -> Right Nothing
               | not (positive distance && positive (inMillimetresPerSecond velocity)
                    && positive (inMillimetresPerSecondSquared acceleration)) -> Left (UnrepresentableLimits :| [])
               | otherwise -> Right (Just (Limits velocity acceleration))
  where
    components = zip [X,Y,Z] (zip3 (toList start) (toList end) (toList (ranges model)))
    malformed = [InvalidPosition axis | (axis,(from,to,_)) <- components,
        not (finite (inMillimetres from) && finite (inMillimetres to))]
    faults = concatMap checkAxis components
    checkAxis (axis,(from,to,Interval low high))
        | from == to = []
        | not (isReferenced axis knowledge) = [MustReference axis]
        | to < low || to > high = [OutsideBounds axis]
        | otherwise = []
    Vector3 sx sy sz = inMillimetres <$> start
    Vector3 ex ey ez = inMillimetres <$> end
    dx = ex-sx; dy = ey-sy; dz = ez-sz
    deltas = [dx,dy,dz]
    distance = sqrt (dx*dx+dy*dy+dz*dz)
    factor = distance / abs dz
    velocity = scale factor (zSpeed model)
    acceleration = scale factor (zAcceleration model)
