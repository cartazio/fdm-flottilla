-- Shared timed polynomial coefficients. Candidate representation.
-- Author: Carter Schonwald
module Fleetholm.Motion.Polynomial
    ( Phase, Problem (..), phase, duration, coefficients ) where

import Data.List.NonEmpty (NonEmpty)
import Fleetholm.Mechanics

-- Increasing powers of normalized local time u=t/duration. The coefficient
-- can be one quantity or a record of joint quantities sharing the same clock.
-- Functor maps coefficients and preserves duration and coefficient order.
-- A linear coordinate projection commutes with evaluation; an arbitrary
-- nonlinear coefficient map is not pointwise composition of the curve.
data Phase coefficient = Phase !(Quantity Time Rational) !(NonEmpty coefficient)
    deriving (Eq, Show, Functor)
data Problem = NonPositiveDuration deriving (Eq, Show)

phase :: Quantity Time Rational -> NonEmpty coefficient -> Either Problem (Phase coefficient)
phase dt cs
    | dt > seconds 0 = Right (Phase dt cs)
    | otherwise = Left NonPositiveDuration

duration :: Phase coefficient -> Quantity Time Rational
duration (Phase dt _) = dt
coefficients :: Phase coefficient -> NonEmpty coefficient
coefficients (Phase _ cs) = cs
