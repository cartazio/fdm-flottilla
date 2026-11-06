-- Exact admission of emitted pressure polynomials. Author: Carter Schonwald
module Fleetholm.Motion.Pressure.Audit
    ( Constraint (..), Limits, limits, constraints, LimitProblem (..)
    , Violation (..), Evidence (..), Finding (..), checkPolynomial
    , JoinPolicy (..), Report (..), Admitted, admit
    , admittedCurve, admittedLimits, admittedJoinPolicy, steps
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Policy (JoinPolicy (..))
import Fleetholm.Polynomial qualified as Poly
import Fleetholm.Motion.Pressure.Advance qualified as P
import Fleetholm.Motion.Pressure.Path qualified as Path
import Fleetholm.Motion.Steps qualified as S
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE

type TimeQ = Quantity Time Rational
type LengthQ = Quantity Length Rational
type SpeedQ = Quantity Speed Rational
type AccelerationQ = Quantity Acceleration Rational

data Constraint = Within !LengthQ !LengthQ | SpeedAtMost !SpeedQ | AccelerationAtMost !AccelerationQ
    deriving (Eq, Show)
newtype Limits = Limits [Constraint] deriving (Eq, Show)
instance Semigroup Limits where
    Limits xs <> Limits ys = Limits (xs ++ ys)
instance Monoid Limits where
    mempty = Limits []
data LimitProblem = ReversedPositionBounds !Int | NegativeSpeedLimit !Int | NegativeAccelerationLimit !Int
    deriving (Eq, Show)

limits :: Foldable f => f Constraint -> Either (NonEmpty LimitProblem) Limits
limits input = case concatMap validate (zip [0..] cs) of
    [] -> Right (Limits cs)
    problem:rest -> Left (problem :| rest)
  where
    cs = toList input
    validate (i,c) = case c of
        Within lo hi -> [ReversedPositionBounds i | lo > hi]
        SpeedAtMost cap -> [NegativeSpeedLimit i | cap < millimetresPerSecond 0]
        AccelerationAtMost cap -> [NegativeAccelerationLimit i | cap < millimetresPerSecondSquared 0]
constraints :: Limits -> [Constraint]
constraints (Limits cs) = cs

data Violation = BelowPosition !LengthQ !LengthQ | AbovePosition !LengthQ !LengthQ
    | SpeedExceeded !SpeedQ !SpeedQ | AccelerationExceeded !AccelerationQ !AccelerationQ
    | VelocityJump !SpeedQ !SpeedQ
    deriving (Eq, Show)
-- Retain the actual contributing polynomial(s), not a guessed source span.
-- PressurePath.attribute can resolve their region indices when a frontend
-- Output is available. The core check does not require G-code or source text.
data Evidence = StationaryPosition | OnPolynomial !P.Polynomial
    | AtJoin !(Maybe P.Polynomial) !(Maybe P.Polynomial) deriving (Eq, Show)
data Finding = Finding
    { observedAt :: !TimeQ, evidence :: !Evidence, violation :: !Violation }
    deriving (Eq, Show)

-- All times are in the compiled curve's nominal coordinate, including negative
-- leading support. A finding contains a violating value, not an extremum claim.
data Report a = Report [Finding] (Either (NonEmpty Finding) a) deriving (Show, Functor)
data Admitted = Admitted !JoinPolicy !Limits !P.Compiled deriving (Eq, Show)
admittedCurve :: Admitted -> P.Compiled
admittedCurve (Admitted _ _ curve) = curve
admittedLimits :: Admitted -> Limits
admittedLimits (Admitted _ ls _) = ls
admittedJoinPolicy :: Admitted -> JoinPolicy
admittedJoinPolicy (Admitted policy _ _) = policy

velocityCoefficients :: P.Polynomial -> [SpeedQ]
velocityCoefficients p = zipWith (\n c -> millimetresPerSecond (n * inMillimetres c / inSeconds (P.polynomialDuration p)))
    [1..] (drop 1 (toList (P.coefficients p)))
accelerationCoefficients :: P.Polynomial -> [AccelerationQ]
accelerationCoefficients p = zipWith (\n c -> millimetresPerSecondSquared (n * inMillimetresPerSecond c / inSeconds (P.polynomialDuration p)))
    [1..] (drop 1 (velocityCoefficients p))
evaluate :: Quantity d Rational -> [Quantity d Rational] -> Rational -> Quantity d Rational
evaluate zero cs u = foldr (\c rest -> add c (scale u rest)) zero cs
velocityAt :: P.Polynomial -> Rational -> SpeedQ
velocityAt p = evaluate (millimetresPerSecond 0) (velocityCoefficients p)

-- Convert quantities only after the bound and coefficients have the same
-- dimension. Scalar root analysis sees one coherent unit in each residual.
violates :: (Quantity d Rational -> Rational) -> Bool -> Quantity d Rational -> [Quantity d Rational]
    -> Maybe (Rational,Quantity d Rational)
violates encode lowerBound cap cs = do
    u <- Poly.negativeWitness (Poly.polynomial residual)
    pure (u,evaluate (scale 0 cap) cs u)
  where
    signed = (if lowerBound then id else map negate) (map encode cs)
    constant = if lowerBound then negate (encode cap) else encode cap
    residual = case signed of [] -> [constant]; c:rest -> c+constant:rest

checkPolynomial :: Limits -> P.Polynomial -> [Finding]
checkPolynomial (Limits cs) p = concatMap check cs
  where
    finding u problem = Finding (add (P.polynomialStart p) (scale u (P.polynomialDuration p))) (OnPolynomial p) problem
    test :: (Quantity d Rational -> Rational) -> Bool -> Quantity d Rational -> [Quantity d Rational]
        -> (Quantity d Rational -> Violation) -> [Finding]
    test encode lowerBound cap values problem = case violates encode lowerBound cap values of
        Nothing -> []
        Just (u,actual) -> [finding u (problem actual)]
    check constraint = case constraint of
        Within lo hi -> test inMillimetres True lo (toList (P.coefficients p)) (BelowPosition lo)
            ++ test inMillimetres False hi (toList (P.coefficients p)) (AbovePosition hi)
        SpeedAtMost cap -> test inMillimetresPerSecond True (scale (-1) cap) (velocityCoefficients p) (SpeedExceeded cap)
            ++ test inMillimetresPerSecond False cap (velocityCoefficients p) (SpeedExceeded cap)
        AccelerationAtMost cap -> test inMillimetresPerSecondSquared True (scale (-1) cap) (accelerationCoefficients p) (AccelerationExceeded cap)
            ++ test inMillimetresPerSecondSquared False cap (accelerationCoefficients p) (AccelerationExceeded cap)

-- Independent constraint failures accumulate. Warnings survive failure.
-- Admission is relative to the exact supplied bounds and join policy; it makes
-- no claim about joint scheduling, jerk, pulse timing, temperature or hardware.
admit :: JoinPolicy -> Limits -> P.Compiled -> Report Admitted
admit policy ls curve = Report warnings $ case sortOn observedAt errors of
    [] -> Right (Admitted policy ls curve)
    problem:rest -> Left (problem :| rest)
  where
    ps = P.polynomials curve
    phaseFaults = concatMap (checkPolynomial ls) ps
    initial = P.compiledSample curve (P.compiledBegin curve)
    emptyFaults = [Finding (P.compiledBegin curve) StationaryPosition problem |
        null ps, Within lo hi <- constraints ls,
        problem <- [BelowPosition lo initial | initial < lo] ++ [AbovePosition hi initial | initial > hi]]
    resting = millimetresPerSecond 0
    jumps = case ps of
        [] -> []
        first:rest -> jump (P.polynomialStart first) Nothing (Just first) resting (velocityAt first 0)
            ++ concat [jump (P.polynomialStart next) (Just previous) (Just next) (velocityAt previous 1) (velocityAt next 0)
                | (previous,next) <- zip ps rest]
            ++ let final = NE.last (first :| rest) in jump (P.compiledEnd curve) (Just final) Nothing (velocityAt final 1) resting
    jump t before after v w = [Finding t (AtJoin before after) (VelocityJump v w) | v /= w]
    warnings = case policy of WarnVelocityJumps -> jumps; RequireContinuousVelocity -> []
    errors = phaseFaults ++ emptyFaults ++ case policy of WarnVelocityJumps -> []; RequireContinuousVelocity -> jumps

-- The admitted curve is retained; a caller cannot swap a different pressure
-- setting or polynomial compilation into this lowering operation.
steps :: S.Precision -> S.Grid Length actuator -> S.StepIndex actuator -> C.Instant C.Print -> Admitted
    -> Either S.Problem ([Path.CompiledCrossing actuator],S.Cursor Length actuator)
steps precision grid initial origin (Admitted _ _ curve) = Path.stepsCompiled precision grid initial origin curve
