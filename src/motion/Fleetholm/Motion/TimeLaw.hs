-- Provisional monotone rest-to-rest polynomial time parameterization.
-- Author: Carter Schonwald
module Fleetholm.Motion.TimeLaw
    ( RestToRest, Problem (..), restToRest, phases, duration, apply ) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Fleetholm.Mechanics
import Fleetholm.Motion.Polynomial qualified as T
import Fleetholm.Polynomial qualified as P

newtype RestToRest = RestToRest (NonEmpty (T.Phase Rational)) deriving (Eq, Show)
data Problem = InitialProgress !Rational | FinalProgress !Rational
    | NonzeroEntryRate | NonzeroExitRate | ProgressJump !Int | RateJump !Int
    | ReverseProgress !Int !(Quantity Time Rational)
    deriving (Eq, Show)

-- Dimensionless progress goes from zero to one, never decreases, and is C1
-- with zero entry/exit rate. Holds are allowed. Positive phase durations are
-- already established by T.Phase. This validates a supplied law; it does not
-- choose a minimum-time law or establish any machine's velocity limits.
restToRest :: NonEmpty (T.Phase Rational) -> Either (NonEmpty Problem) RestToRest
restToRest input = case NE.nonEmpty problems of
    Nothing -> Right (RestToRest input)
    Just failures -> Left failures
  where
    ps = NE.toList input
    polynomial = P.polynomial . NE.toList . T.coefficients
    value phase = P.evaluate (polynomial phase)
    -- Canonical private rate coefficients are progress per second.
    rate phase u = P.evaluate (P.derivative (polynomial phase)) u / inSeconds (T.duration phase)
    initial = NE.head input
    final = NE.last input
    starts = scanl add (seconds 0) (map T.duration ps)
    problems = [InitialProgress (value initial 0) | value initial 0 /= 0]
        ++ [FinalProgress (value final 1) | value final 1 /= 1]
        ++ [NonzeroEntryRate | rate initial 0 /= 0]
        ++ [NonzeroExitRate | rate final 1 /= 0]
        ++ concat [ [ProgressJump i | value before 1 /= value after 0]
                    ++ [RateJump i | rate before 1 /= rate after 0]
                  | (i,before,after) <- zip3 [1..] ps (drop 1 ps) ]
        ++ [ReverseProgress i (add start (scale u (T.duration phase))) |
            (i,start,phase) <- zip3 [0..] starts ps,
            Just u <- [P.negativeWitness (P.derivative (polynomial phase))]]

phases :: RestToRest -> NonEmpty (T.Phase Rational)
phases (RestToRest ps) = ps
duration :: RestToRest -> Quantity Time Rational
duration = foldl1 add . fmap T.duration . phases

-- A shared law can be applied to every joint's coordinate polynomial. It
-- preserves path order and endpoints. Resulting joint limits still require
-- independent admission: progress feasibility alone is not joint feasibility.
apply :: RestToRest -> NonEmpty (Quantity d Rational) -> NonEmpty (T.Phase (Quantity d Rational))
apply law geometry = T.substitute geometry <$> phases law
