{-# LANGUAGE RoleAnnotations #-}
-- Candidate coordinate actions for rigid mechanisms. Author: Carter Schonwald
module Fleetholm.Reference.Frame
    ( Angle, radians, inRadians, Axis (..), Problem (..)
    , Point, point, coordinates, Vector, vector, components
    , Transform, identity, rotation, checkedRotation, translation, compose, inverse, relative
    , applyPoint, applyVector
    , rotationRows, translationVector
    ) where

import Fleetholm.Mechanics
import Fleetholm.Vector (Vector3 (..))

type Angle scalar = Quantity PlaneAngle scalar
data Axis = X | Y | Z deriving (Eq, Show)
data Problem = NonFiniteAngle deriving (Eq, Show)

type role Point nominal representational
newtype Point frame scalar = Point (Vector3 (Quantity Length scalar)) deriving (Eq, Show)
type role Vector nominal nominal representational
newtype Vector frame dimension scalar = Vector (Vector3 (Quantity dimension scalar)) deriving (Eq, Show)
point :: Vector3 (Quantity Length scalar) -> Point frame scalar
point = Point
coordinates :: Point frame scalar -> Vector3 (Quantity Length scalar)
coordinates (Point p) = p
vector :: Vector3 (Quantity dimension scalar) -> Vector frame dimension scalar
vector = Vector
components :: Vector frame dimension scalar -> Vector3 (Quantity dimension scalar)
components (Vector v) = v

type Matrix scalar = Vector3 (Vector3 scalar)
-- Maps coordinates expressed in 'from' into coordinates expressed in 'to'.
-- Translation is expressed in the destination frame. Frame labels are nominal:
-- Data.Coerce cannot turn work coordinates into machine coordinates.
type role Transform nominal nominal representational
data Transform from to scalar = Transform !(Matrix scalar) !(Vector3 (Quantity Length scalar)) deriving (Eq, Show)

-- Read-only coordinate observations for differential calculations. They do
-- not provide a constructor for arbitrary matrices masquerading as rotations.
rotationRows :: Transform from to scalar -> Vector3 (Vector3 scalar)
rotationRows (Transform r _) = r
translationVector :: Transform from to scalar -> Vector to Length scalar
translationVector (Transform _ t) = Vector t

zipV :: (a -> b -> c) -> Vector3 a -> Vector3 b -> Vector3 c
zipV f (Vector3 a b c) (Vector3 x y z) = Vector3 (f a x) (f b y) (f c z)
unit :: Num scalar => Matrix scalar
unit = Vector3 (Vector3 1 0 0) (Vector3 0 1 0) (Vector3 0 0 1)
zero :: Num scalar => Vector3 (Quantity Length scalar)
zero = millimetres <$> Vector3 0 0 0
transpose :: Matrix scalar -> Matrix scalar
transpose (Vector3 (Vector3 a b c) (Vector3 d e f) (Vector3 g h i)) =
    Vector3 (Vector3 a d g) (Vector3 b e h) (Vector3 c f i)
dot :: Num scalar => Vector3 scalar -> Vector3 scalar -> scalar
dot (Vector3 a b c) (Vector3 x y z) = a*x+b*y+c*z
multiply :: Num scalar => Matrix scalar -> Matrix scalar -> Matrix scalar
multiply a b = (\row -> dot row <$> transpose b) <$> a
act :: Num scalar => Matrix scalar -> Vector3 (Quantity d scalar) -> Vector3 (Quantity d scalar)
act matrix (Vector3 x y z) = (\(Vector3 a b c) -> add (add (scale a x) (scale b y)) (scale c z)) <$> matrix

identity :: Num scalar => Transform frame frame scalar
identity = Transform unit zero
translation :: Num scalar => Vector to Length scalar -> Transform from to scalar
translation (Vector offset) = Transform unit offset
-- Smooth mathematical map: usable at ordinary scalars or AD scalars.
-- Like point/translation, this does not establish finite-value admissibility.
rotation :: Floating scalar => Axis -> Angle scalar -> Transform from to scalar
rotation axis angleQ = Transform matrix zero
  where
    angle = inRadians angleQ
    c = cos angle; s = sin angle
    matrix = case axis of
        X -> Vector3 (Vector3 1 0 0) (Vector3 0 c (-s)) (Vector3 0 s c)
        Y -> Vector3 (Vector3 c 0 s) (Vector3 0 1 0) (Vector3 (-s) 0 c)
        Z -> Vector3 (Vector3 c (-s) 0) (Vector3 s c 0) (Vector3 0 0 1)

-- Concrete input validation stays outside the differentiable expression.
checkedRotation :: Axis -> Angle Double -> Either Problem (Transform from to Double)
checkedRotation axis angle
    | isNaN value || isInfinite value = Left NonFiniteAngle
    | otherwise = Right (rotation axis angle)
  where value = inRadians angle

-- compose outer inner applies inner first: (R,t)(S,u) = (RS, Ru+t).
-- The model contains rotations and translations, not arbitrary matrices.
-- Inverse uses transpose; numerical laws are subject to rounding and finite
-- representability. This representation is not an admissibility certificate.
compose :: Num scalar => Transform middle to scalar -> Transform from middle scalar -> Transform from to scalar
compose (Transform r t) (Transform s u) = Transform (multiply r s) (zipV add (act r u) t)
inverse :: Num scalar => Transform from to scalar -> Transform to from scalar
inverse (Transform r t) = Transform rt (scale (-1) <$> act rt t)
  where rt = transpose r

-- Two mechanisms can move in the same world. Their relative transform is
-- independent of any shared rigid placement of that world frame.
relative :: Num scalar => Transform tool world scalar -> Transform work world scalar -> Transform tool work scalar
relative tool work = compose (inverse work) tool

applyPoint :: Num scalar => Transform from to scalar -> Point from scalar -> Point to scalar
applyPoint (Transform r t) (Point p) = Point (zipV add (act r p) t)
applyVector :: Num scalar => Transform from to scalar -> Vector from d scalar -> Vector to d scalar
-- A spatial vector's coordinate action at one instant. Relative velocity in
-- moving frames also requires derivatives of the frame transformation.
applyVector (Transform r _) (Vector v) = Vector (act r v)
