{-# LANGUAGE RoleAnnotations #-}
-- Candidate coordinate actions for rigid mechanisms. Author: Carter Schonwald
module Fleetholm.Reference.Frame
    ( Angle, radians, inRadians, Axis (..), Problem (..)
    , Point, point, coordinates, Vector, vector, components
    , Transform, identity, rotation, translation, compose, inverse, relative
    , applyPoint, applyVector
    ) where

import Fleetholm.Mechanics
import Fleetholm.Vector (Vector3 (..))

newtype Angle scalar = Angle scalar deriving (Eq, Show)
radians :: scalar -> Angle scalar
radians = Angle
inRadians :: Angle scalar -> scalar
inRadians (Angle a) = a
data Axis = X | Y | Z deriving (Eq, Show)
data Problem = NonFiniteAngle deriving (Eq, Show)

type role Point nominal
newtype Point frame = Point (Vector3 (Quantity Length Double)) deriving (Eq, Show)
type role Vector nominal nominal
newtype Vector frame dimension = Vector (Vector3 (Quantity dimension Double)) deriving (Eq, Show)
point :: Vector3 (Quantity Length Double) -> Point frame
point = Point
coordinates :: Point frame -> Vector3 (Quantity Length Double)
coordinates (Point p) = p
vector :: Vector3 (Quantity dimension Double) -> Vector frame dimension
vector = Vector
components :: Vector frame dimension -> Vector3 (Quantity dimension Double)
components (Vector v) = v

type Matrix = Vector3 (Vector3 Double)
-- Maps coordinates expressed in 'from' into coordinates expressed in 'to'.
-- Translation is expressed in the destination frame. Frame labels are nominal:
-- Data.Coerce cannot turn work coordinates into machine coordinates.
type role Transform nominal nominal
data Transform from to = Transform !Matrix !(Vector3 (Quantity Length Double)) deriving (Eq, Show)

zipV :: (a -> b -> c) -> Vector3 a -> Vector3 b -> Vector3 c
zipV f (Vector3 a b c) (Vector3 x y z) = Vector3 (f a x) (f b y) (f c z)
unit :: Matrix
unit = Vector3 (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1)
zero :: Vector3 (Quantity Length Double)
zero = millimetres <$> Vector3 0 0 0
transpose :: Matrix -> Matrix
transpose (Vector3 (Vector3 a b c) (Vector3 d e f) (Vector3 g h i)) =
    Vector3 (Vector3 a d g) (Vector3 b e h) (Vector3 c f i)
dot :: Vector3 Double -> Vector3 Double -> Double
dot (Vector3 a b c) (Vector3 x y z) = a*x+b*y+c*z
multiply :: Matrix -> Matrix -> Matrix
multiply a b = (\row -> dot row <$> transpose b) <$> a
act :: Matrix -> Vector3 (Quantity d Double) -> Vector3 (Quantity d Double)
act matrix (Vector3 x y z) = (\(Vector3 a b c) -> add (add (scale a x) (scale b y)) (scale c z)) <$> matrix

identity :: Transform frame frame
identity = Transform unit zero
translation :: Vector to Length -> Transform from to
translation (Vector offset) = Transform unit offset
rotation :: Axis -> Angle Double -> Either Problem (Transform from to)
rotation axis (Angle angle)
    | isNaN angle || isInfinite angle = Left NonFiniteAngle
    | otherwise = Right (Transform matrix zero)
  where
    c = cos angle; s = sin angle
    matrix = case axis of
        X -> Vector3 (Vector3 1 0 0) (Vector3 0 c (-s)) (Vector3 0 s c)
        Y -> Vector3 (Vector3 c 0 s) (Vector3 0 1 0) (Vector3 (-s) 0 c)
        Z -> Vector3 (Vector3 c (-s) 0) (Vector3 s c 0) (Vector3 0 0 1)

-- compose outer inner applies inner first: (R,t)(S,u) = (RS, Ru+t).
-- The constructors admit rigid rotations only. Inverse uses transpose rather
-- than a general matrix inverse. Laws hold up to floating-point rounding here.
compose :: Transform middle to -> Transform from middle -> Transform from to
compose (Transform r t) (Transform s u) = Transform (multiply r s) (zipV add (act r u) t)
inverse :: Transform from to -> Transform to from
inverse (Transform r t) = Transform rt (scale (-1) <$> act rt t)
  where rt = transpose r

-- Two mechanisms can move in the same world. Their relative transform is
-- independent of any shared rigid placement of that world frame.
relative :: Transform tool world -> Transform work world -> Transform tool work
relative tool work = compose (inverse work) tool

applyPoint :: Transform from to -> Point from -> Point to
applyPoint (Transform r t) (Point p) = Point (zipV add (act r p) t)
applyVector :: Transform from to -> Vector from d -> Vector to d
-- A spatial vector's coordinate action at one instant. Relative velocity in
-- moving frames also requires derivatives of the frame transformation.
applyVector (Transform r _) (Vector v) = Vector (act r v)
