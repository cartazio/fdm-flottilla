-- Exact finite input-shaping kernels. Author: Carter Schonwald
-- This is a reference denotation, not a selected real-time representation.
module Fleetholm.Motion.InputShaper
    ( Kernel, Problem (..), kernel, impulses, isConvex
    , Support (..), support, requiredInterval, shape, shapeVector
    ) where

import Fleetholm.Mechanics
import Fleetholm.Vector
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

type TimeQ = Quantity Time Rational
type LengthQ = Quantity Length Rational

-- Canonical nonzero weights keyed by sampling offset. Unit mass and zero first
-- moment are maintained by construction. Signed weights are allowed; convexity
-- is a separate property, not an implicit clipping or admissibility policy.
newtype Kernel = Kernel (Map TimeQ Rational) deriving (Eq, Show)
data Problem = ZeroTotalWeight deriving (Eq, Show)

-- Traditional pulses are (delay,weight). Normalize and reverse their delays,
-- then center at their weighted mean: sample at t + meanDelay - delay.
-- Delay origin, input order and duplicate delays have no semantic significance.
kernel :: NonEmpty (TimeQ,Rational) -> Either Problem Kernel
kernel pulses
    | total == 0 = Left ZeroTotalWeight
    | otherwise = Right $ canonical
        [(difference center delay,weight/total) | (delay,weight) <- NE.toList pulses]
  where
    total = sum (snd <$> pulses)
    center = scale (1/total) (foldl' add (seconds 0) [scale weight delay | (delay,weight) <- NE.toList pulses])

canonical :: [(TimeQ,Rational)] -> Kernel
canonical = Kernel . Map.filter (/= 0) . Map.fromListWith (+)

impulses :: Kernel -> [(TimeQ,Rational)]
impulses (Kernel coefficients) = Map.toAscList coefficients

-- Exact convolution, with coincident impulses collected. No re-centering is
-- necessary: masses multiply and first moments add for unit-mass kernels.
-- This lawful exact algebra makes no reassociation claim for floating kernels.
instance Semigroup Kernel where
    a <> b = canonical [(add u v,x*y) | (u,x) <- impulses a, (v,y) <- impulses b]

instance Monoid Kernel where
    mempty = Kernel (Map.singleton (seconds 0) 1)

isConvex :: Kernel -> Bool
isConvex = all ((>= 0) . snd) . impulses

-- Past and future input needed at one output time. Runtime activation lead is
-- future support; the output tail after nominal motion ends is past support.
data Support = Support { past :: !TimeQ, future :: !TimeQ } deriving (Eq, Show)

support :: Kernel -> Support
support k = Support (scale (-1) (minimum offsets)) (maximum offsets)
  where offsets = seconds 0 : map fst (impulses k)

requiredInterval :: Kernel -> TimeQ -> (TimeQ,TimeQ)
requiredInterval k time = let Support before after = support k
                         in (difference time before,add time after)

shape :: Kernel -> (TimeQ -> LengthQ) -> TimeQ -> LengthQ
shape k trajectory time = foldl' add (millimetres 0)
    [scale weight (trajectory (add time offset)) | (offset,weight) <- impulses k]

-- Shaping acts on Cartesian components before actuator kinematics. Independent
-- axis kernels cannot in general be exchanged with a coordinate-mixing map.
shapeVector :: Vector3 Kernel -> (TimeQ -> Vector3 LengthQ) -> TimeQ -> Vector3 LengthQ
shapeVector (Vector3 sx sy sz) trajectory time = Vector3
    (shape sx (\t -> let Vector3 x _ _ = trajectory t in x) time)
    (shape sy (\t -> let Vector3 _ y _ = trajectory t in y) time)
    (shape sz (\t -> let Vector3 _ _ z = trajectory t in z) time)
