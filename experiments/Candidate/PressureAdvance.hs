-- Exact piecewise-polynomial pressure-advance reference.
-- Author: Carter Schonwald
module Candidate.PressureAdvance
    ( Participation (..), Piece, piece, Problem (..), Window, window, halfWidth
    , Mode (..), Track, restExtended, nominal, sample, trackDuration
    ) where

import Candidate.Mechanics
import Data.List.NonEmpty (NonEmpty (..))
import Data.Traversable (mapAccumL)

type LengthQ = Quantity Length Rational
type TimeQ = Quantity Time Rational
data Participation = Eligible | Ineligible deriving (Eq, Show)
newtype Advance = Advance TimeQ deriving (Eq, Show)
data Piece = Piece !TimeQ !(Quantity Speed Rational) !(Quantity Acceleration Rational) !Advance !Participation
    deriving (Eq, Show)
data Problem = NonPositiveDuration | NegativeAdvance | NonPositiveWindow deriving (Eq, Show)

piece :: TimeQ -> Quantity Speed Rational -> Quantity Acceleration Rational -> TimeQ -> Participation
    -> Either (NonEmpty Problem) Piece
piece dt speed acceleration advance eligibility = case faults of
    [] -> Right (Piece dt speed acceleration (Advance advance) eligibility)
    p:ps -> Left (p :| ps)
  where
    faults = [NonPositiveDuration | dt <= seconds 0] ++ [NegativeAdvance | advance < seconds 0]

newtype Window = Window TimeQ deriving (Eq, Show)

halfWidth :: Window -> TimeQ
halfWidth (Window h) = h

-- The caller supplies the full smoothing width. Its half is required on both
-- sides of an observation; this is a noncausal trajectory transform.
window :: TimeQ -> Either Problem Window
window width | width > seconds 0 = Right (Window (scale (1/2) width))
             | otherwise = Left NonPositiveWindow

data Mode = Disabled | Smoothed !Window deriving (Eq, Show)
data Stamped = Stamped !TimeQ !LengthQ !Piece deriving (Eq, Show)
data Track = Track !LengthQ !LengthQ !TimeQ !(NonEmpty Stamped) deriving (Eq, Show)

-- Nominal positions are accumulated exactly, so adjacent pieces agree on
-- position. Velocity may change at a boundary. Constant exterior extension is
-- explicit in this constructor; live queue support is a separate obligation.
restExtended :: LengthQ -> NonEmpty Piece -> Track
restExtended initial pieces = Track initial final total stamped
  where
    step (time,position) p@(Piece dt speed acceleration _ _) =
        ((add time dt,add position (acceleratedDistance speed acceleration dt)),Stamped time position p)
    ((total,final),stamped) = mapAccumL step (seconds 0,initial) pieces

trackDuration :: Track -> TimeQ
trackDuration (Track _ _ total _) = total

nominal :: Track -> TimeQ -> LengthQ
nominal (Track initial final total pieces) time
    | time < seconds 0 = initial
    | time >= total = final
    | otherwise = foldr at final pieces
  where
    at (Stamped start position (Piece dt speed acceleration _ _)) rest
        | time >= start && time < add start dt = add position (acceleratedDistance speed acceleration (difference time start))
        | otherwise = rest

sample :: Mode -> Track -> TimeQ -> LengthQ
sample Disabled track time = nominal track time
sample (Smoothed (Window h)) (Track initial final total pieces) time =
    foldl' add (add before after) (contribution <$> pieces)
  where
    left = difference time h
    right = add time h
    zero = millimetres 0
    before = weighted initial zero zero left (min right (seconds 0))
    after = weighted final zero zero (max left total) right
    contribution (Stamped start position (Piece dt speed acceleration (Advance coefficient) eligibility)) =
        let local = difference time start
            advance = case eligibility of Eligible -> coefficient; Ineligible -> seconds 0
            velocity = advanceSpeed speed acceleration local
            c0 = add (add position (acceleratedDistance speed acceleration local)) (travelDistance velocity advance)
            c1 = travelDistance (advanceSpeed velocity acceleration advance) h
            c2 = acceleratedDistance (millimetresPerSecond 0) acceleration h
        in weighted c0 c1 c2 (max left start) (min right (add start dt))
    -- u=(x-time)/h. After normalization the triangular weight is 1-|u|,
    -- so each polynomial coefficient and the integrated result have length
    -- units. There is no untyped integral carrying hidden powers of seconds.
    weighted c0 c1 c2 lo hi
        | lo >= hi = zero
        | otherwise = add (integrate 1 lo (min hi time)) (integrate (-1) (max lo time) hi)
      where
        integrate sign a b
            | a >= b = zero
            | otherwise =
                let u = ratio (difference a time) h
                    v = ratio (difference b time) h
                    power :: Int -> Rational
                    power n = (v^n-u^n)/fromIntegral n
                    i0 = power 1 + sign*power 2
                    i1 = power 2 + sign*power 3
                    i2 = power 3 + sign*power 4
                in add (add (scale i0 c0) (scale i1 c1)) (scale i2 c2)
