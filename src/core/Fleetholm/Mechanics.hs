{-# LANGUAGE RoleAnnotations #-}
-- Provisional coherent mechanical quantities. Author: Carter Schonwald
-- Canonical units here are millimetres and seconds. Shape/scalar separation in
-- Edward Kmett's linear informed the scalar parameter; this is not its API.
-- No Num instance: multiplication can change dimension and must say which one.
module Fleetholm.Mechanics
    ( Quantity, Length, Area, Speed, Acceleration, SquaredSpeed, Time
    , PlaneAngle, AngularSpeed, AngularAcceleration
    , radians, inRadians, radiansPerSecond, inRadiansPerSecond
    , radiansPerSecondSquared, inRadiansPerSecondSquared
    , squareMillimetres, inSquareMillimetres, squareLength, ratio
    , millimetres, metres, millimetresPerSecond, millimetresPerSecondSquared
    , inMillimetres, inMillimetresPerSecond, inMillimetresPerSecondSquared
    , inSquareMillimetresPerSquareSecond
    , squareMillimetresPerSquareSecond
    , seconds, inSeconds
    , add, difference, scale, squareSpeed, rootSpeed, brakingBudget, stoppingDistance
    , travelTime, travelDistance, advanceSpeed, acceleratedDistance
    , approximate, exactEncoding
    ) where

data Length
data Area
data Speed
data Acceleration
data SquaredSpeed
data Time
-- Semantic angular dimensions: radians are dimensionless in SI, but angle,
-- angular rate, and linear distance are distinct inputs to our operations.
data PlaneAngle
data AngularSpeed
data AngularAcceleration

type role Quantity nominal representational
newtype Quantity dimension scalar = Quantity scalar deriving (Eq, Ord, Show)

radians :: a -> Quantity PlaneAngle a
radians = Quantity
inRadians :: Quantity PlaneAngle a -> a
inRadians (Quantity x) = x
radiansPerSecond :: a -> Quantity AngularSpeed a
radiansPerSecond = Quantity
inRadiansPerSecond :: Quantity AngularSpeed a -> a
inRadiansPerSecond (Quantity x) = x
radiansPerSecondSquared :: a -> Quantity AngularAcceleration a
radiansPerSecondSquared = Quantity
inRadiansPerSecondSquared :: Quantity AngularAcceleration a -> a
inRadiansPerSecondSquared (Quantity x) = x

-- These assign units, not admissibility. Physical-domain and finite-value
-- validation belongs to the consuming operation; negative displacement and
-- nonnegative segment length need not have identical admissible domains.
millimetres :: a -> Quantity Length a
millimetres = Quantity

metres :: Num a => a -> Quantity Length a
metres = Quantity . (1000 *)

millimetresPerSecond :: a -> Quantity Speed a
millimetresPerSecond = Quantity

millimetresPerSecondSquared :: a -> Quantity Acceleration a
millimetresPerSecondSquared = Quantity

inMillimetres :: Quantity Length a -> a
inMillimetres (Quantity x) = x

squareMillimetres :: a -> Quantity Area a
squareMillimetres = Quantity

inSquareMillimetres :: Quantity Area a -> a
inSquareMillimetres (Quantity x) = x

squareLength :: Num a => Quantity Length a -> Quantity Area a
squareLength (Quantity x) = Quantity (x*x)

-- Same-dimension division yields a dimensionless scalar. The consumer is
-- responsible for the denominator's domain and for any semantic role wrapper.
ratio :: Fractional a => Quantity d a -> Quantity d a -> a
ratio (Quantity x) (Quantity y) = x/y

inMillimetresPerSecond :: Quantity Speed a -> a
inMillimetresPerSecond (Quantity x) = x

inMillimetresPerSecondSquared :: Quantity Acceleration a -> a
inMillimetresPerSecondSquared (Quantity x) = x

inSquareMillimetresPerSquareSecond :: Quantity SquaredSpeed a -> a
inSquareMillimetresPerSquareSecond (Quantity x) = x

squareMillimetresPerSquareSecond :: a -> Quantity SquaredSpeed a
squareMillimetresPerSquareSecond = Quantity

seconds :: a -> Quantity Time a
seconds = Quantity

inSeconds :: Quantity Time a -> a
inSeconds (Quantity x) = x

add :: Num a => Quantity d a -> Quantity d a -> Quantity d a
add (Quantity x) (Quantity y) = Quantity (x + y)

difference :: Num a => Quantity d a -> Quantity d a -> Quantity d a
difference (Quantity x) (Quantity y) = Quantity (x - y)

scale :: Num a => a -> Quantity d a -> Quantity d a
scale factor (Quantity x) = Quantity (factor * x)

squareSpeed :: Num a => Quantity Speed a -> Quantity SquaredSpeed a
squareSpeed (Quantity speed) = Quantity (speed * speed)

rootSpeed :: Floating a => Quantity SquaredSpeed a -> Quantity Speed a
rootSpeed (Quantity speed2) = Quantity (sqrt speed2)

brakingBudget :: Num a => Quantity Acceleration a -> Quantity Length a -> Quantity SquaredSpeed a
brakingBudget (Quantity acceleration) (Quantity distance) = Quantity (2 * acceleration * distance)

-- Requires nonzero acceleration; the caller's physical domain refines this to
-- positive braking acceleration. This is a unit-correct equation, not validation.
stoppingDistance :: Fractional a => Quantity SquaredSpeed a -> Quantity Acceleration a -> Quantity Length a
stoppingDistance (Quantity speed2) (Quantity acceleration) = Quantity (speed2 / (2 * acceleration))

travelTime :: Fractional a => Quantity Length a -> Quantity Speed a -> Quantity Time a
travelTime (Quantity distance) (Quantity speed) = Quantity (distance / speed)

travelDistance :: Num a => Quantity Speed a -> Quantity Time a -> Quantity Length a
travelDistance (Quantity speed) (Quantity time) = Quantity (speed*time)

advanceSpeed :: Num a => Quantity Speed a -> Quantity Acceleration a -> Quantity Time a -> Quantity Speed a
advanceSpeed (Quantity speed) (Quantity acceleration) (Quantity time) = Quantity (speed + acceleration * time)

acceleratedDistance :: Fractional a => Quantity Speed a -> Quantity Acceleration a -> Quantity Time a -> Quantity Length a
acceleratedDistance (Quantity speed) (Quantity acceleration) (Quantity time) =
    Quantity ((speed + acceleration * time / 2) * time)

approximate :: Quantity d Rational -> Maybe (Quantity d Double)
approximate (Quantity x)
    | isInfinite y || isNaN y = Nothing
    | otherwise = Just (Quantity y)
  where
    y = fromRational x

-- Exact value of a finite floating encoding, not recovery of a pre-rounding real.
exactEncoding :: Quantity d Double -> Maybe (Quantity d Rational)
exactEncoding (Quantity x)
    | isInfinite x || isNaN x = Nothing
    | otherwise = Just (Quantity (toRational x))
