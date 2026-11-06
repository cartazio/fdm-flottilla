{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional typed firmware stepper setup; admission/capability selection is separate.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.StepperConfiguration
    ( Tag, resolve, Pin, pin, pinNumber, Edge (..), PulseTicks, pulseTickCount
    , PulseRounding (..), quantizePulse, Setup (..), Problem (..), encode, decode
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Text (Text)
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin (Pin)
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.StepperCommand qualified as C
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Mechanics

type role Tag nominal
newtype Tag device = Tag Int32 deriving (Eq,Show)
type role PulseTicks nominal
newtype PulseTicks device = PulseTicks Word32 deriving (Eq,Show)
-- Canonical host encodings. BothEdges still requires board/driver capability
-- selection; representing the command does not establish hardware support.
data Edge = Rising | Falling | BothEdges deriving (Eq,Show)
data PulseRounding = TruncateNominal | RoundUpNominal deriving (Eq,Show)
data Setup actuator device = Setup
    { object :: !(C.ObjectId actuator device), stepPin :: !(Pin device), directionPin :: !(Pin device)
    , edge :: !Edge, pulse :: !(PulseTicks device)
    } deriving (Eq,Show)
data Problem = Dictionary !D.Problem | NegativePulse | PulseOutOfRange !Integer
    | IntegerFailure !W.IntegerProblem | UnexpectedTag !Int32 | UnexpectedObject !Word32
    | InvalidEdge !Int32 deriving (Eq,Show)

resolve :: D.Dictionary -> Either D.Problem (Tag device)
resolve dictionary = Tag <$> D.commandId
    "config_stepper oid=%c step_pin=%c dir_pin=%c invert_step=%c step_pulse_ticks=%u" dictionary

pin :: D.Dictionary -> Text -> Either Problem (Pin device)
pin dictionary name = first Dictionary (Pin.resolve dictionary name)
-- The firmware decoder retains uint32 pin arguments, including Linux GPIO
-- identities above 255, despite the schema's percent-c format annotation.
pinNumber :: Pin device -> Word32
pinNumber = Pin.number
pulseTickCount :: PulseTicks device -> Word32
pulseTickCount (PulseTicks value) = value

-- Conditional on the supplied nominal rate. RoundUpNominal avoids shortening
-- the requested width at that rate; it does not bound clock drift or GPIO timing.
-- TruncateNominal matches upstream's conversion rule on nonnegative durations,
-- using rational nominal inputs rather than promising floating-point identity.
quantizePulse :: PulseRounding -> Clock.Rate device -> Quantity Time Rational -> Either Problem (PulseTicks device)
quantizePulse rounding rate duration
    | inSeconds duration < 0 = Left NegativePulse
    | ticks > toInteger (maxBound :: Word32) = Left (PulseOutOfRange ticks)
    | otherwise = Right (PulseTicks (fromInteger ticks))
  where
    nominal = inSeconds duration * Clock.ticksPerSecond rate
    ticks = case rounding of TruncateNominal -> floor nominal; RoundUpNominal -> ceiling nominal

encode :: Tag device -> Setup actuator device -> ByteString
encode (Tag tag) (Setup oid step direction mode width) = B.concat
    [W.encodeInt32 W.NativeBits tag,word (fromIntegral (C.objectIdValue oid))
    ,word (pinNumber step),word (pinNumber direction)
    ,W.encodeInt32 W.NativeBits (case mode of Rising -> 0; Falling -> 1; BothEdges -> -1)
    ,word (pulseTickCount width)]
  where word = W.encodeWord32 W.NativeBits

decode :: Tag device -> C.ObjectId actuator device -> ByteString -> Either Problem (Setup actuator device,ByteString)
decode (Tag expected) oid bytes = do
    (tag,afterTag) <- signed bytes
    if tag /= expected then Left (UnexpectedTag tag) else do
        (actual,afterObject) <- word afterTag
        if actual /= fromIntegral (C.objectIdValue oid) then Left (UnexpectedObject actual) else do
            (step,afterStep) <- word afterObject
            (direction,afterDirection) <- word afterStep
            (mode,afterMode) <- signed afterDirection
            mode' <- case mode of 0 -> Right Rising; 1 -> Right Falling; -1 -> Right BothEdges; _ -> Left (InvalidEdge mode)
            (width,rest) <- word afterMode
            pure (Setup oid (Pin.fromNumber step) (Pin.fromNumber direction) mode' (PulseTicks width),rest)
  where
    word = first IntegerFailure . W.decodeWord32
    signed = first IntegerFailure . W.decodeInt32
