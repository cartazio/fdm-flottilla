{-# LANGUAGE GADTs #-}
-- Whole-interval admission of supplied joint polynomials. Candidate API.
-- Author: Carter Schonwald
module Fleetholm.Motion.JointPath
    ( Units (..), Limits (..), Boundaries (..), Join (..), Violation (..), Problem (..)
    , Admitted, admit, admittedLimits, admittedBoundaries, phases, steps
    ) where

import Control.Monad (foldM)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Sequence qualified as Seq
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Polynomial qualified as P

-- A small explicit table relating each coordinate to its time derivatives.
-- It prevents selecting angular rates for a linear path, without introducing
-- a general dimensional arithmetic framework into this candidate.
data Units coordinate speed acceleration where
    Linear :: Units Length Speed Acceleration
    Rotary :: Units PlaneAngle AngularSpeed AngularAcceleration

data Limits coordinate speed acceleration = Limits
    { minimumPosition :: !(Quantity coordinate Rational)
    , maximumPosition :: !(Quantity coordinate Rational)
    , maximumSpeed :: !(Quantity speed Rational)
    , maximumAcceleration :: !(Quantity acceleration Rational)
    } deriving (Eq, Show)
data Boundaries speed = Boundaries
    { entryVelocity :: !(Quantity speed Rational), exitVelocity :: !(Quantity speed Rational) }
    deriving (Eq, Show)
data Join = Entry | Between !Int | Exit deriving (Eq, Show)
data Violation coordinate speed acceleration
    = BelowPosition !(Quantity coordinate Rational) !(Quantity coordinate Rational)
    | AbovePosition !(Quantity coordinate Rational) !(Quantity coordinate Rational)
    | SpeedExceeded !(Quantity speed Rational) !(Quantity speed Rational)
    | AccelerationExceeded !(Quantity acceleration Rational) !(Quantity acceleration Rational)
    deriving (Eq, Show)
data Problem coordinate speed acceleration
    = ReversedPositionBounds | NegativeSpeedLimit | NegativeAccelerationLimit
    | OnPhase !Int !(Quantity Time Rational) !(Violation coordinate speed acceleration)
    | PositionJump !Int !(Quantity Time Rational) !(Quantity coordinate Rational) !(Quantity coordinate Rational)
    | VelocityJump !Join !(Quantity Time Rational) !(Quantity speed Rational) !(Quantity speed Rational)
    deriving (Eq, Show)

-- Retain the exact phases checked; lowering cannot substitute another curve.
data Admitted coordinate speed acceleration = Admitted
    !(Limits coordinate speed acceleration) !(Boundaries speed) !(NonEmpty (S.PolynomialPhase coordinate))
    deriving (Eq, Show)
admittedLimits :: Admitted coordinate speed acceleration -> Limits coordinate speed acceleration
admittedLimits (Admitted limits _ _) = limits
admittedBoundaries :: Admitted coordinate speed acceleration -> Boundaries speed
admittedBoundaries (Admitted _ boundaries _) = boundaries
phases :: Admitted coordinate speed acceleration -> NonEmpty (S.PolynomialPhase coordinate)
phases (Admitted _ _ ps) = ps

-- Time is local to the supplied path. Phase numbers and Between indices are
-- zero-based; Between i identifies the start of phase i. Bounds are inclusive.
-- Invalid limits accumulate before path analysis; independent path failures
-- then accumulate. No whole-machine, jerk, force, or approximation claim.
admit :: Units coordinate speed acceleration -> Limits coordinate speed acceleration -> Boundaries speed
    -> NonEmpty (S.PolynomialPhase coordinate)
    -> Either (NonEmpty (Problem coordinate speed acceleration)) (Admitted coordinate speed acceleration)
admit units limits boundaries input = case NE.nonEmpty invalid of
    Just problems -> Left problems
    Nothing -> case NE.nonEmpty findings of
        Just problems -> Left problems
        Nothing -> Right (Admitted limits boundaries input)
  where
    invalid = [ReversedPositionBounds | minimumPosition limits > maximumPosition limits]
        ++ [NegativeSpeedLimit | speedValue units (maximumSpeed limits) < 0]
        ++ [NegativeAccelerationLimit | accelerationValue units (maximumAcceleration limits) < 0]
    ps = NE.toList input
    starts = scanl add (seconds 0) (map S.polynomialDuration ps)
    indexed = zip3 [0..] starts ps
    position p u = evaluateQuantity (NE.head (S.polynomialCoefficients p)) (toList (S.polynomialCoefficients p)) u
    velocity p u = speed units (P.evaluate (velocityPolynomial units p) u)
    jump at t before after = [VelocityJump at t before after | before /= after]
    findings = concatMap (\(i,t,p) -> checkPhase units limits i t p) indexed
        ++ jump Entry (seconds 0) (entryVelocity boundaries) (velocity (NE.head input) 0)
        ++ concat [ [PositionJump i t (position previous 1) (position next 0) | position previous 1 /= position next 0]
                    ++ jump (Between i) t (velocity previous 1) (velocity next 0)
                  | (previous,(i,t,next)) <- zip ps (drop 1 indexed) ]
        ++ jump Exit (last starts) (velocity (NE.last input) 1) (exitVelocity boundaries)

coordinateValue :: Units q v a -> Quantity q Rational -> Rational
coordinateValue Linear = inMillimetres
coordinateValue Rotary = inRadians
speedValue :: Units q v a -> Quantity v Rational -> Rational
speedValue Linear = inMillimetresPerSecond
speedValue Rotary = inRadiansPerSecond
accelerationValue :: Units q v a -> Quantity a Rational -> Rational
accelerationValue Linear = inMillimetresPerSecondSquared
accelerationValue Rotary = inRadiansPerSecondSquared
speed :: Units q v a -> Rational -> Quantity v Rational
speed Linear = millimetresPerSecond
speed Rotary = radiansPerSecond
acceleration :: Units q v a -> Rational -> Quantity a Rational
acceleration Linear = millimetresPerSecondSquared
acceleration Rotary = radiansPerSecondSquared

evaluateQuantity :: Quantity d Rational -> [Quantity d Rational] -> Rational -> Quantity d Rational
evaluateQuantity witness cs u = foldr (\c rest -> add c (scale u rest)) (scale 0 witness) cs
coordinatePolynomial :: Units q v a -> S.PolynomialPhase q -> P.Polynomial
coordinatePolynomial units = P.polynomial . map (coordinateValue units) . toList . S.polynomialCoefficients
-- Canonical coefficients are mm or rad, duration is seconds. Each derivative
-- divides by duration, so the reconstructed rates have mm/s or rad/s, etc.
timeDerivative :: S.PolynomialPhase q -> P.Polynomial -> P.Polynomial
timeDerivative phase = P.polynomial . map (/ inSeconds (S.polynomialDuration phase)) . P.coefficients . P.derivative
velocityPolynomial :: Units q v a -> S.PolynomialPhase q -> P.Polynomial
velocityPolynomial units phase = timeDerivative phase (coordinatePolynomial units phase)

checkPhase :: Units q v a -> Limits q v a -> Int -> Quantity Time Rational -> S.PolynomialPhase q -> [Problem q v a]
checkPhase units limits i start phase =
    test True (coordinateValue units (minimumPosition limits)) position (BelowPosition (minimumPosition limits) . positionAt)
    ++ test False (coordinateValue units (maximumPosition limits)) position (AbovePosition (maximumPosition limits) . positionAt)
    ++ symmetric (speedValue units (maximumSpeed limits)) velocity (SpeedExceeded (maximumSpeed limits) . speed units . P.evaluate velocity)
    ++ symmetric (accelerationValue units (maximumAcceleration limits)) accel
        (AccelerationExceeded (maximumAcceleration limits) . acceleration units . P.evaluate accel)
  where
    position = coordinatePolynomial units phase
    velocity = timeDerivative phase position
    accel = timeDerivative phase velocity
    cs = S.polynomialCoefficients phase
    positionAt = evaluateQuantity (NE.head cs) (toList cs)
    symmetric cap p make = test True (-cap) p make ++ test False cap p make
    test lowerBound cap p make = case P.negativeWitness (P.polynomial residual) of
        Nothing -> []
        Just u -> [OnPhase i (add start (scale u (S.polynomialDuration phase))) (make u)]
      where
        signed = map (if lowerBound then id else negate) (P.coefficients p)
        constant = if lowerBound then -cap else cap
        residual = case signed of [] -> [constant]; c:rest -> c+constant:rest

steps :: S.Precision -> S.Grid q actuator -> S.StepIndex actuator -> C.Instant C.Print -> Admitted q v a
    -> Either S.Problem ([S.Crossing q actuator],S.Cursor q actuator)
steps precision grid initial origin admitted = do
    cursor <- S.start grid initial origin (NE.head (S.polynomialCoefficients (NE.head (phases admitted))))
    (output,final) <- foldM advance (Seq.empty,cursor) (phases admitted)
    pure (toList output,final)
  where
    advance (output,cursor) phase = do
        (crossings,final) <- S.advancePolynomial precision phase cursor
        pure (output <> Seq.fromList crossings,final)
