{-# LANGUAGE RoleAnnotations #-}
-- Provisional crossing quantization and pulse selection. Author: Carter Schonwald
module Fleetholm.Motion.Pulse
    ( Request, request, atTick, direction, payload
    , Rounding (..), QuantizationProblem (..), quantize
    , Policy, keepAll, cancelWithin, WindowProblem (..)
    , Buffer, empty, pending, Problem (..), Decision (..)
    , append, commitPending, releaseThrough
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as S

type role Request nominal nominal representational
data Request actuator device a = Request !(C.Tick device) !S.Direction a
    deriving (Eq, Show, Functor)

request :: C.Tick device -> S.Direction -> a -> Request actuator device a
request = Request

atTick :: Request actuator device a -> C.Tick device
atTick (Request t _ _) = t

direction :: Request actuator device a -> S.Direction
direction (Request _ d _) = d

payload :: Request actuator device a -> a
payload (Request _ _ a) = a

data Rounding = Floor | Ceiling | NearestTiesUp deriving (Eq, Show)
data QuantizationProblem device = AmbiguousTicks !(C.Tick device) !(C.Tick device) deriving (Eq, Show)

-- Every rounding choice is monotone. Agreement at both bounds certifies that
-- every possible crossing time maps to the same tick. Ambiguity is retained,
-- rather than resolved by an unadvertised midpoint or scheduling adjustment.
quantize :: Rounding -> C.Clock C.Print device -> S.Crossing dimension actuator
    -> Either (QuantizationProblem device) (Request actuator device (S.Crossing dimension actuator))
quantize rounding clock crossing
    | lo == hi = Right (Request lo (S.direction crossing) crossing)
    | otherwise = Left (AmbiguousTicks lo hi)
  where
    lo = convert (S.earliest crossing)
    hi = convert (S.latest crossing)
    convert t = rounded (C.toTicks clock t)
    rounded = case rounding of
        Floor -> C.floorTick
        Ceiling -> C.ceilingTick
        NearestTiesUp -> C.floorTick . C.tickPosition . (+ (1/2)) . C.tickCoordinate

-- A cancellation threshold in device ticks, derived from seconds and an
-- explicit rate. It need not be an integer; the comparison is exact and strict.
type role Policy nominal
data Policy device = KeepAll | CancelWithin !Rational deriving (Eq, Show)
data WindowProblem = NonPositiveWindow deriving (Eq, Show)

keepAll :: Policy device
keepAll = KeepAll

cancelWithin :: C.Rate device -> Quantity Time Rational -> Either WindowProblem (Policy device)
cancelWithin rate width
    | width > seconds 0 = Right (CancelWithin (C.ticksPerSecond rate * inSeconds width))
    | otherwise = Left NonPositiveWindow

type role Buffer nominal nominal representational
data Buffer actuator device a = Buffer !(Policy device) !(Maybe (C.Tick device)) !(Maybe (Request actuator device a))
    deriving (Eq, Show)

empty :: Policy device -> Buffer actuator device a
empty policy = Buffer policy Nothing Nothing

pending :: Buffer actuator device a -> Maybe (Request actuator device a)
pending (Buffer _ _ p) = p

data Problem device = NonIncreasingTicks !(C.Tick device) !(C.Tick device) deriving (Eq, Show)
data Decision actuator device a
    = Released !(Request actuator device a)
    | Cancelled !(Request actuator device a) !(Request actuator device a)
    deriving (Eq, Show, Functor)

-- All input timestamps, including cancelled requests, must increase strictly.
-- This is a proposed admission contract. It does not silently shift colliding
-- ticks or infer pulse-width / direction-setup constraints.
append :: Request actuator device a -> Buffer actuator device a
    -> Either (Problem device) ([Decision actuator device a],Buffer actuator device a)
append next (Buffer policy previous held) = case previous of
    Just lastTick | atTick next <= lastTick -> Left (NonIncreasingTicks lastTick (atTick next))
    _ -> Right $ case policy of
        KeepAll -> ([Released next],Buffer policy (Just (atTick next)) Nothing)
        CancelWithin threshold -> case held of
            Just old | direction old /= direction next && separation old next < threshold ->
                ([Cancelled old next],Buffer policy (Just (atTick next)) Nothing)
            _ -> (maybe [] (\old -> [Released old]) held,Buffer policy (Just (atTick next)) (Just next))
  where separation a b = fromInteger (C.tickCount (atTick b)-C.tickCount (atTick a))

-- Commitment releases the pending request from this cancellation policy.
-- These pure values make no claim about transport or physical execution.
commitPending :: Buffer actuator device a -> ([Decision actuator device a],Buffer actuator device a)
commitPending (Buffer policy previous held) =
    (maybe [] (\old -> [Released old]) held,Buffer policy previous Nothing)

-- Release a pending request if due. This is not a publication watermark:
-- it does not forbid later input before the supplied deadline, and it does not
-- close the stream or release future pending requests.
releaseThrough :: C.Tick device -> Buffer actuator device a
    -> ([Decision actuator device a],Buffer actuator device a)
releaseThrough deadline buffer = case pending buffer of
    Just old | atTick old <= deadline -> commitPending buffer
    _ -> ([],buffer)
