-- Shared timed polynomial coefficients. Candidate representation.
-- Author: Carter Schonwald
module Fleetholm.Motion.Polynomial
    ( Phase, Problem (..), phase, duration, coefficients, substitute ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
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

-- Compose a coordinate polynomial q with a dimensionless polynomial s(t).
-- This performs polynomial substitution, not coefficientwise mapping. The
-- resulting duration is that of s; no sampling or curve fitting is involved.
substitute :: NonEmpty (Quantity d Rational) -> Phase Rational -> Phase (Quantity d Rational)
substitute outer (Phase dt inner) = Phase dt (go outer)
  where
    go (c :| []) = c :| []
    go (c :| d:rest) = case times (NE.toList inner) (NE.toList (go (d :| rest))) of
        [] -> c :| []
        x:xs -> add c x :| xs
    zero = scale 0 (NE.head outer)
    times [] _ = []
    times _ [] = []
    times (x:xs) ys = plus (scale x <$> ys) (zero : times xs ys)
    plus [] ys = ys
    plus xs [] = xs
    plus (x:xs) (y:ys) = add x y : plus xs ys
