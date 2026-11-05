-- A dimensioned normal form for one braking-bound recurrence.
-- Author: Carter Schonwald
-- Exact reference algebra only, not full lookahead or a chosen runtime layout.
module Fleetholm.Reference.Braking
    ( Segment, segment, Boundary, boundary, boundarySquared, step
    , Transfer, summarize, apply, inspect
    ) where

import Fleetholm.Mechanics

type Bound = Quantity SquaredSpeed Rational
data Segment = Segment !Bound !Bound deriving (Eq, Show)
newtype Boundary = Boundary Bound deriving (Eq, Show)

segment :: Quantity Speed Rational -> Quantity Acceleration Rational
    -> Quantity Length Rational -> Maybe Segment
segment velocity acceleration distance
    | inMillimetresPerSecond velocity < 0
      || inMillimetresPerSecondSquared acceleration < 0
      || inMillimetres distance < 0 = Nothing
    | otherwise = Just (Segment (squareSpeed velocity) (brakingBudget acceleration distance))

boundary :: Quantity Speed Rational -> Maybe Boundary
boundary velocity
    | inMillimetresPerSecond velocity < 0 = Nothing
    | otherwise = Just (Boundary (squareSpeed velocity))

boundarySquared :: Boundary -> Bound
boundarySquared (Boundary value) = value

step :: Segment -> Boundary -> Boundary
step (Segment cap budget) (Boundary exit) = Boundary (min cap (add exit budget))

-- On nonnegative inputs min(c,x+b) = min(c,x+min(c,b)). Thus every finite
-- summary stores 0 <= budget <= cap; identity needs no floating infinity.
-- The positive-domain restriction belongs in Boundary, not an informal comment
-- attached to an unrestricted Rational argument.
data Transfer = Identity | Transfer !Bound !Bound deriving (Eq, Show)

summarize :: Segment -> Transfer
summarize (Segment cap budget) = Transfer cap (min cap budget)

instance Semigroup Transfer where
    Identity <> right = right
    left <> Identity = left
    Transfer c b <> Transfer d e =
        let cap = min c (add b d)
        in Transfer cap (min cap (add b e))

instance Monoid Transfer where
    mempty = Identity

apply :: Transfer -> Boundary -> Boundary
apply Identity exit = exit
apply (Transfer cap budget) (Boundary exit) = Boundary (min cap (add exit budget))

inspect :: Transfer -> Maybe (Bound, Bound)
inspect Identity = Nothing
inspect (Transfer cap budget) = Just (cap, budget)
