{-# LANGUAGE RoleAnnotations #-}
-- Exact half-step crossing reference. Author: Carter Schonwald
module Fleetholm.Motion.Steps
    ( Pitch, pitch, stepDistance, Grid, grid
    , StepIndex, stepIndex, stepCount, Direction (..)
    , Precision, precision, Phase, phase, Problem (..)
    , Cursor, start, index, position, time, commandedPosition
    , Crossing, direction, destination, boundary, earliest, latest
    , advance, PolynomialPhase, polynomialPhase, advancePolynomial
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Polynomial qualified as P
import Data.List (sortBy)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE

type LengthQ = Quantity Length Rational
type TimeQ = Quantity Time Rational

newtype Pitch = Pitch LengthQ deriving (Eq, Show)
newtype Precision = Precision TimeQ deriving (Eq, Show)
data Problem = NonPositivePitch | NonPositivePrecision | NonPositiveDuration | OutsideInitialCell | DiscontinuousPosition
    deriving (Eq, Show)

pitch :: LengthQ -> Either Problem Pitch
pitch p | p > millimetres 0 = Right (Pitch p)
        | otherwise = Left NonPositivePitch

stepDistance :: Pitch -> LengthQ
stepDistance (Pitch p) = p

precision :: TimeQ -> Either Problem Precision
precision p | p > seconds 0 = Right (Precision p)
            | otherwise = Left NonPositivePrecision

-- Grid origin is a commanded actuator coordinate, not a measured position.
type role Grid nominal
data Grid actuator = Grid !Pitch !LengthQ deriving (Eq, Show)

grid :: Pitch -> LengthQ -> Grid actuator
grid = Grid

type role StepIndex nominal
newtype StepIndex actuator = StepIndex Integer deriving (Eq, Ord, Show)

stepIndex :: Integer -> StepIndex actuator
stepIndex = StepIndex

stepCount :: StepIndex actuator -> Integer
stepCount (StepIndex n) = n

data Direction = Forward | Backward deriving (Eq, Show)
data Phase = Phase !TimeQ !(Quantity Speed Rational) !(Quantity Acceleration Rational)
    deriving (Eq, Show)

phase :: TimeQ -> Quantity Speed Rational -> Quantity Acceleration Rational -> Either Problem Phase
phase dt v a | dt > seconds 0 = Right (Phase dt v a)
             | otherwise = Left NonPositiveDuration

type role Cursor nominal
data Cursor actuator = Cursor !(Grid actuator) !(StepIndex actuator) !(C.Instant C.Print) !LengthQ
    deriving (Eq, Show)

start :: Grid actuator -> StepIndex actuator -> C.Instant C.Print -> LengthQ -> Either Problem (Cursor actuator)
start g@(Grid (Pitch p) _) n t x
    | x >= difference center half && x <= add center half = Right (Cursor g n t x)
    | otherwise = Left OutsideInitialCell
  where
    center = gridPosition g n
    half = scale (1/2) p

index :: Cursor actuator -> StepIndex actuator
index (Cursor _ n _ _) = n

position :: Cursor actuator -> LengthQ
position (Cursor _ _ _ x) = x

time :: Cursor actuator -> C.Instant C.Print
time (Cursor _ _ t _) = t

commandedPosition :: Cursor actuator -> LengthQ
commandedPosition (Cursor g n _ _) = gridPosition g n

gridPosition :: Grid actuator -> StepIndex actuator -> LengthQ
gridPosition (Grid (Pitch p) origin) (StepIndex n) = add origin (scale (fromInteger n) p)

type role Crossing nominal
data Crossing actuator = Crossing !Direction !(StepIndex actuator) !LengthQ !(C.Instant C.Print) !(C.Instant C.Print)
    deriving (Eq, Show)

direction :: Crossing actuator -> Direction
direction (Crossing d _ _ _ _) = d

destination :: Crossing actuator -> StepIndex actuator
destination (Crossing _ n _ _ _) = n

boundary :: Crossing actuator -> LengthQ
boundary (Crossing _ _ x _ _) = x

earliest, latest :: Crossing actuator -> C.Instant C.Print
earliest (Crossing _ _ _ lo _) = lo
latest (Crossing _ _ _ _ hi) = hi

-- Compile one continuous quadratic phase, splitting at its exact stationary
-- point. Endpoint ties retain the current index: a boundary must be exceeded
-- to create a crossing. A later phase may leave that boundary at its start.
-- Thus a mere tangent touch emits nothing, and a plateau has no invented steps.
-- These are proposed crossing semantics, not the upstream pulse-filter policy.
advance :: Precision -> Phase -> Cursor actuator -> ([Crossing actuator], Cursor actuator)
advance (Precision epsilon) (Phase dt v a) (Cursor g@(Grid (Pitch p) _) initial origin x0) =
    (events,Cursor g final (C.after dt origin) (at dt))
  where
    at t = add x0 (acceleratedDistance v a t)
    turning = seconds (-inMillimetresPerSecond v / inMillimetresPerSecondSquared a)
    ranges
        | a /= millimetresPerSecondSquared 0 && turning > seconds 0 && turning < dt =
            [(seconds 0,turning),(turning,dt)]
        | otherwise = [(seconds 0,dt)]
    (events,final) = pieces initial ranges
    pieces n [] = ([],n)
    pieces n ((lo,hi):rest) =
        let (current,n') = monotone n lo hi
            (following,n'') = pieces n' rest
        in (current ++ following,n'')
    monotone n lo hi
        | at hi == at lo = ([],n)
        | otherwise = emit n
      where
        d = if at hi > at lo then Forward else Backward
        sign = case d of Forward -> 1; Backward -> -1
        beyond value target = case d of Forward -> value > target; Backward -> value < target
        emit current@(StepIndex count)
            | not (beyond (at hi) target) = ([],current)
            | otherwise =
                let next = StepIndex (count+sign)
                    (l,u) = root target lo hi
                    crossing = Crossing d next target (C.after l origin) (C.after u origin)
                    (rest,lastIndex) = emit next
                in (crossing:rest,lastIndex)
          where target = add (gridPosition g current) (scale (fromInteger sign/2) p)
        -- Every requested root lies in an injective monotone range. Rational
        -- bisection produces a closed enclosure, avoiding a rounded sqrt and
        -- leaving MCU-clock quantization to a separate lowering boundary.
        root target l u
            | at l == target = (l,l)
            | at u == target = (u,u)
            | difference u l <= epsilon = (l,u)
            | beyond (at mid) target = root target l mid
            | otherwise = root target mid u
          where mid = scale (1/2) (add l u)

-- Absolute position coefficients in normalized local time u=t/duration. Every
-- coefficient has length units. This accepts any finite degree; the pressure
-- compiler currently produces at most quartics. No implicit fitting is done.
data PolynomialPhase = PolynomialPhase !TimeQ !(NonEmpty LengthQ) deriving (Eq, Show)

polynomialPhase :: TimeQ -> NonEmpty LengthQ -> Either Problem PolynomialPhase
polynomialPhase dt cs | dt > seconds 0 = Right (PolynomialPhase dt cs)
                      | otherwise = Left NonPositiveDuration

-- Exact reference: enumerate possible grid planes using a Bernstein image
-- bound, isolate their roots, and process them in algebraic order. This is a
-- correctness-oriented alternative to the quadratic monotone cell walk.
advancePolynomial :: Precision -> PolynomialPhase -> Cursor actuator
    -> Either Problem ([Crossing actuator],Cursor actuator)
advancePolynomial (Precision epsilon) (PolynomialPhase dt cs) (Cursor g@(Grid (Pitch p) gridOrigin) initial origin x0)
    | NE.head cs /= x0 = Left DiscontinuousPosition
    | otherwise = Right (events,Cursor g final (C.after dt origin) (foldl1 add cs))
  where
    -- Normalize position to grid steps and time to [0,1]. The scalar root solver
    -- never receives an unlabeled mixture of physical units.
    normalizedStart = ratio (difference (NE.head cs) gridOrigin) p
    normalizedTail = [ratio c p | c <- NE.tail cs]
    curve = P.polynomial (normalizedStart:normalizedTail)
    (low,high) = P.unitBounds curve
    planes = [ceiling (low-1/2)..floor (high-1/2)]
    candidates = sortBy (\(_,a) (_,b) -> P.compareRoots a b)
        [(k,r) | k <- planes, let shifted = P.polynomial ((normalizedStart-fromInteger k-1/2):normalizedTail)
               , r <- case P.roots shifted of P.Everywhere -> []; P.Finite rs -> rs
               , P.lower r /= 1
               , P.lower r == 0 && P.upper r == 0 || P.signBefore r /= P.signAfter r]
    (events,final) = consume initial candidates
    consume current [] = ([],current)
    consume current@(StepIndex n) ((k,r):rest)
        | P.signAfter r > 0 && n == k = emit Forward (StepIndex (k+1))
        | P.signAfter r < 0 && n == k+1 = emit Backward (StepIndex k)
        | otherwise = consume current rest
      where
        emit d next =
            let narrow = until (\q -> scale (P.upper q-P.lower q) dt <= epsilon) P.refine r
                target = add gridOrigin (scale (fromInteger k+1/2) p)
                event = Crossing d next target (C.after (scale (P.lower narrow) dt) origin) (C.after (scale (P.upper narrow) dt) origin)
                (following,lastIndex) = consume next rest
            in (event:following,lastIndex)
