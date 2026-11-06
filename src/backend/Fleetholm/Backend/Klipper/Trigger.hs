{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Firmware trigger-group vocabulary. Lifecycle and timing admission belong to
-- the host operation; a decoded report is not a correlated query completion.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Trigger
    ( Group, group, number, Reason, reason, reasonCode
    , endstopHit, hostRequest, pastEndTime, commsTimeout
    , Tags, resolve, encodeSetup, Command (..), encode, encodeStop
    , Report, canTrigger, triggerReason, reportedClock, decodeReport, Problem (..) ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C

type role Group nominal nominal
newtype Group event device = Group Word8 deriving (Eq,Show)
-- An object identity, not evidence of allocation or an active trigger cycle.
group :: Word8 -> Group event device
group = Group
number :: Group event device -> Word8
number (Group oid) = oid

-- These meanings are the pinned Klipper host's convention. Firmware retains
-- arbitrary reason bytes, including zero; preserve unknown values on input.
newtype Reason = Reason Word8 deriving (Eq,Show)
reason :: Word8 -> Reason
reason = Reason
reasonCode :: Reason -> Word8
reasonCode (Reason value) = value
endstopHit, hostRequest, pastEndTime, commsTimeout :: Reason
endstopHit = Reason 1
hostRequest = Reason 2
pastEndTime = Reason 3
commsTimeout = Reason 4

type role Tags nominal
data Tags device = Tags !Int32 !Int32 !Int32 !Int32 !Int32 !Int32 deriving (Eq,Show)
resolve :: D.Dictionary -> Either D.Problem (Tags device)
resolve dictionary = Tags
    <$> D.commandId "config_trsync oid=%c" dictionary
    <*> D.commandId "trsync_start oid=%c report_clock=%u report_ticks=%u expire_reason=%c" dictionary
    <*> D.commandId "trsync_set_timeout oid=%c clock=%u" dictionary
    <*> D.commandId "trsync_trigger oid=%c reason=%c" dictionary
    <*> D.commandId "stepper_stop_on_trigger oid=%c trsync_oid=%c" dictionary
    <*> D.responseId "trsync_state oid=%c can_trigger=%c trigger_reason=%c clock=%u" dictionary

-- Wire commands: report_ticks is a raw count of this device's timer ticks;
-- zero disables periodic reports. Start clears previous callbacks and timeout,
-- then enables triggering. It does NOT establish a watchdog by itself.
type role Command nominal
data Command device = Start !(C.WireTick device) !Word32 !Reason
    | SetTimeout !(C.WireTick device) | Fire !Reason deriving (Eq,Show)

message :: Int32 -> [Word32] -> ByteString
message tag fields = W.encodeInt32 W.NativeBits tag <> B.concat (map (W.encodeWord32 W.NativeBits) fields)
encodeSetup :: Tags device -> Group event device -> ByteString
encodeSetup (Tags tag _ _ _ _ _) target = message tag [fromIntegral (number target)]
encode :: Tags device -> Group event device -> Command device -> ByteString
encode (Tags _ start timeout fire _ _) target command = case command of
    Start at ticks why -> message start [oid,C.wireValue at,ticks,code why]
    SetTimeout at -> message timeout [oid,C.wireValue at]
    Fire why -> message fire [oid,code why]
  where
    oid = fromIntegral (number target)
    code = fromIntegral . reasonCode

-- The firmware allows each motor's stop callback to be registered only once
-- until fired or cleared. A host lifecycle must enforce that global ownership.
encodeStop :: Tags device -> Group event device -> S.ObjectId motor device -> ByteString
encodeStop (Tags _ _ _ _ tag _) target motor = message tag
    [fromIntegral (S.objectIdValue motor),fromIntegral (number target)]

type role Report nominal nominal
data Report event device = Report !Bool !Reason !(C.WireTick device) deriving (Eq,Show)
canTrigger :: Report event device -> Bool
canTrigger (Report active _ _) = active
triggerReason :: Report event device -> Reason
triggerReason (Report _ why _) = why
-- A task-report timestamp, or zero in an explicit Fire reply. Zero can also
-- arise from timer wrap; the field cannot identify which path produced it.
-- Neither path supplies the actual trigger instant or a physical position.
reportedClock :: Report event device -> C.WireTick device
reportedClock (Report _ _ at) = at

data Problem = IntegerFailure !W.IntegerProblem | UnexpectedResponse !Int32
    | UnexpectedObject !Word8 !Word8 | InvalidObject !Word32
    | InvalidFlag !Word32 | InvalidReason !Word32 | TrailingResponse !ByteString deriving (Eq,Show)
decodeReport :: Tags device -> Group event device -> ByteString -> Either Problem (Report event device)
decodeReport (Tags _ _ _ _ _ expected) target bytes = do
    (tag,body) <- first IntegerFailure (W.decodeInt32 bytes)
    if tag /= expected then Left (UnexpectedResponse tag) else do
        (oid,afterObject) <- word body
        if oid > 255 then Left (InvalidObject oid)
            else if fromIntegral oid /= number target then Left (UnexpectedObject (number target) (fromIntegral oid))
            else do
                (active,afterFlag) <- word afterObject
                (why,afterReason) <- word afterFlag
                (at,rest) <- word afterReason
                if active > 1 then Left (InvalidFlag active)
                    else if why > 255 then Left (InvalidReason why)
                    else if not (B.null rest) then Left (TrailingResponse rest)
                    else Right (Report (active == 1) (Reason (fromIntegral why)) (C.wireTick at))
  where word = first IntegerFailure . W.decodeWord32
