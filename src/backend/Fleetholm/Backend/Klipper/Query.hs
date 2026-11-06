{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneDeriving #-}
-- Typed firmware observations; no estimator or counter-unwrapping policy.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Query
    ( Query (..), Position, positionCount, EndstopState, reportedHoming, reportedNextClock, pinHigh
    , Tags, resolve, encodeRequest, decodeResponse, Problem (..), Flag (..) ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C

-- Firmware's signed step counter, not an encoder measurement or an unwrapped
-- planner StepIndex. Retain actuator and MCU identity until a caller interprets it.
type role Position nominal nominal
newtype Position actuator device = PositionReading Int32 deriving (Eq,Show)
positionCount :: Position actuator device -> Int32
positionCount (PositionReading count) = count

-- The firmware's homing flag survives a sampled trigger. next_clock can be
-- stale, even when that flag is set. Neither field certifies a trigger time,
-- active sampling, stopped motion, or an established coordinate reference.
type role EndstopState nominal nominal
data EndstopState sensor device = EndstopReading !Bool !(C.WireTick device) !Bool deriving (Eq,Show)
reportedHoming, pinHigh :: EndstopState sensor device -> Bool
reportedHoming (EndstopReading homing _ _) = homing
pinHigh (EndstopReading _ _ high) = high
reportedNextClock :: EndstopState sensor device -> C.WireTick device
reportedNextClock (EndstopReading _ clock _) = clock

type role Query nominal nominal
data Query device value where
    Uptime :: Query device (C.Tick device)
    Counter :: Query device (C.WireTick device)
    StepperPosition :: Stepper.ObjectId actuator device -> Query device (Position actuator device)
    Endstop :: E.Input sensor device -> Query device (EndstopState sensor device)
deriving instance Eq (Query device value)
deriving instance Show (Query device value)

type role Tags nominal nominal
data Tags device value = Tags !(Query device value) !Int32 !Int32 deriving (Eq,Show)
data Problem = IntegerFailure !W.IntegerProblem | UnexpectedResponse !Int32
    | UnexpectedObject !Word8 !Word8 | InvalidObject !Word32
    | InvalidFlag !Flag !Word32
    | TrailingResponse !ByteString deriving (Eq,Show)
data Flag = HomingFlag | PinValue deriving (Eq,Show)

resolve :: Query device value -> D.Dictionary -> Either D.Problem (Tags device value)
resolve query dictionary = case query of
    Uptime -> tags "get_uptime" "uptime high=%u clock=%u"
    Counter -> tags "get_clock" "clock clock=%u"
    StepperPosition _ -> tags "stepper_get_position oid=%c" "stepper_position oid=%c pos=%i"
    Endstop _ -> tags "endstop_query_state oid=%c" "endstop_state oid=%c homing=%c next_clock=%u pin_value=%c"
  where
    tags command response = Tags query <$> D.commandId command dictionary <*> D.responseId response dictionary

encodeRequest :: Tags device value -> ByteString
encodeRequest (Tags query command _) = W.encodeInt32 W.NativeBits command <> case query of
    StepperPosition oid -> W.encodeWord32 W.NativeBits (fromIntegral (Stepper.objectIdValue oid))
    Endstop input -> W.encodeWord32 W.NativeBits (fromIntegral (E.number input))
    _ -> B.empty

-- One firmware response occupies one frame. Full uptime is reconstructed in
-- Integer; low counter words stay wrapped until a caller supplies epoch evidence.
decodeResponse :: Tags device value -> ByteString -> Either Problem value
decodeResponse (Tags query _ expected) bytes = do
    (tag,body) <- first IntegerFailure (W.decodeInt32 bytes)
    if tag /= expected then Left (UnexpectedResponse tag) else do
        (value,rest) <- case query of
            Uptime -> do
                (high,afterHigh) <- word body
                (low,afterLow) <- word afterHigh
                pure (C.tick (toInteger high * 4294967296 + toInteger low),afterLow)
            Counter -> do
                (low,afterLow) <- word body
                pure (C.wireTick low,afterLow)
            StepperPosition oid -> do
                afterObject <- object (Stepper.objectIdValue oid) body
                (count,afterCount) <- first IntegerFailure (W.decodeInt32 afterObject)
                pure (PositionReading count,afterCount)
            Endstop input -> do
                afterObject <- object (E.number input) body
                (homing,afterHoming) <- flag HomingFlag afterObject
                (clock,afterClock) <- word afterHoming
                (high,afterPin) <- flag PinValue afterClock
                pure (EndstopReading homing (C.wireTick clock) high,afterPin)
        if B.null rest then Right value else Left (TrailingResponse rest)
  where
    word = first IntegerFailure . W.decodeWord32
    object expectedObject body = do
        (actual,rest) <- word body
        if actual > 255 then Left (InvalidObject actual)
            else if fromIntegral actual /= expectedObject
                then Left (UnexpectedObject expectedObject (fromIntegral actual)) else Right rest
    flag field body = do
        (value,rest) <- word body
        if value > 1 then Left (InvalidFlag field value) else Right (value == 1,rest)
