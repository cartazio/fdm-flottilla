{-# LANGUAGE RoleAnnotations #-}
-- Provisional coherent mechanical quantities. Author: Carter Schonwald
-- Canonical units here are millimetres and seconds. Shape/scalar separation in
-- Edward Kmett's linear informed the scalar parameter; this is not its API.
-- No Num instance: multiplication can change dimension and must say which one.
module Candidate.Mechanics
    ( Quantity, Length, Speed, Acceleration, SquaredSpeed
    , millimetres, metres, millimetresPerSecond, millimetresPerSecondSquared
    , inMillimetres, inMillimetresPerSecond, inMillimetresPerSecondSquared
    , inSquareMillimetresPerSquareSecond
    , add, scale, squareSpeed, brakingBudget, stoppingDistance
    , approximate, exactEncoding
    ) where

data Length
data Speed
data Acceleration
data SquaredSpeed

type role Quantity nominal representational
newtype Quantity dimension scalar = Quantity scalar deriving (Eq, Ord, Show)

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

inMillimetresPerSecond :: Quantity Speed a -> a
inMillimetresPerSecond (Quantity x) = x

inMillimetresPerSecondSquared :: Quantity Acceleration a -> a
inMillimetresPerSecondSquared (Quantity x) = x

inSquareMillimetresPerSquareSecond :: Quantity SquaredSpeed a -> a
inSquareMillimetresPerSquareSecond (Quantity x) = x

add :: Num a => Quantity d a -> Quantity d a -> Quantity d a
add (Quantity x) (Quantity y) = Quantity (x + y)

scale :: Num a => a -> Quantity d a -> Quantity d a
scale factor (Quantity x) = Quantity (factor * x)

squareSpeed :: Num a => Quantity Speed a -> Quantity SquaredSpeed a
squareSpeed (Quantity speed) = Quantity (speed * speed)

brakingBudget :: Num a => Quantity Acceleration a -> Quantity Length a -> Quantity SquaredSpeed a
brakingBudget (Quantity acceleration) (Quantity distance) = Quantity (2 * acceleration * distance)

-- Requires nonzero acceleration; the caller's physical domain refines this to
-- positive braking acceleration. This is a unit-correct equation, not validation.
stoppingDistance :: Fractional a => Quantity SquaredSpeed a -> Quantity Acceleration a -> Quantity Length a
stoppingDistance (Quantity speed2) (Quantity acceleration) = Quantity (speed2 / (2 * acceleration))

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
