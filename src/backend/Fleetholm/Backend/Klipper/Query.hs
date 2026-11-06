{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneDeriving #-}
-- Typed firmware observations; no estimator or counter-unwrapping policy.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Query
    ( Query (..), Position, positionCount, Tags, resolve, encodeRequest, decodeResponse, Problem (..) ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.StepperCommand qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C

-- Firmware's signed step counter, not an encoder measurement or an unwrapped
-- planner StepIndex. Retain actuator and MCU identity until a caller interprets it.
type role Position nominal nominal
newtype Position actuator device = PositionReading Int32 deriving (Eq,Show)
positionCount :: Position actuator device -> Int32
positionCount (PositionReading count) = count

type role Query nominal nominal
data Query device value where
    Uptime :: Query device (C.Tick device)
    Counter :: Query device (C.WireTick device)
    StepperPosition :: Stepper.ObjectId actuator device -> Query device (Position actuator device)
deriving instance Eq (Query device value)
deriving instance Show (Query device value)

type role Tags nominal nominal
data Tags device value = Tags !(Query device value) !Int32 !Int32 deriving (Eq,Show)
data Problem = IntegerFailure !W.IntegerProblem | UnexpectedResponse !Int32
    | UnexpectedObject !Word8 !Word8 | InvalidObject !Word32
    | TrailingResponse !ByteString deriving (Eq,Show)

resolve :: Query device value -> D.Dictionary -> Either D.Problem (Tags device value)
resolve query dictionary = case query of
    Uptime -> tags "get_uptime" "uptime high=%u clock=%u"
    Counter -> tags "get_clock" "clock clock=%u"
    StepperPosition _ -> tags "stepper_get_position oid=%c" "stepper_position oid=%c pos=%i"
  where
    tags command response = Tags query <$> D.commandId command dictionary <*> D.responseId response dictionary

encodeRequest :: Tags device value -> ByteString
encodeRequest (Tags query command _) = W.encodeInt32 W.NativeBits command <> case query of
    StepperPosition oid -> W.encodeWord32 W.NativeBits (fromIntegral (Stepper.objectIdValue oid))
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
                (object,afterObject) <- word body
                if object > 255 then Left (InvalidObject object) else pure ()
                let expectedObject = Stepper.objectIdValue oid
                if fromIntegral object /= expectedObject
                    then Left (UnexpectedObject expectedObject (fromIntegral object)) else pure ()
                (count,afterCount) <- first IntegerFailure (W.decodeInt32 afterObject)
                pure (PositionReading count,afterCount)
        if B.null rest then Right value else Left (TrailingResponse rest)
  where
    word = first IntegerFailure . W.decodeWord32
