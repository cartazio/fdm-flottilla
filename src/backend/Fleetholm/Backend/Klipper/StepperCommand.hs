{-# LANGUAGE RoleAnnotations #-}
-- A typed firmware-command language, separate from scheduling policy.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.StepperCommand
    ( Tag, tag, Tags, tags, TagProblem (..), ObjectId, objectId, objectIdValue
    , Command (..), encode, decode, Problem (..)
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty)
import Data.Word (Word8, Word32)

newtype Tag = Tag Int32 deriving (Eq, Show)
type role Tags nominal
data Tags device = Tags !Tag !Tag !Tag deriving (Eq, Show)
data TagProblem = DuplicateTags deriving (Eq, Show)

tag :: Int32 -> Tag
tag = Tag

-- The actual command IDs come from a device's identified dictionary. These
-- values do not themselves certify that the dictionary was negotiated.
tags :: Tag -> Tag -> Tag -> Either TagProblem (Tags device)
tags queue direction reset
    | queue == direction || queue == reset || direction == reset = Left DuplicateTags
    | otherwise = Right (Tags queue direction reset)

type role ObjectId nominal nominal
newtype ObjectId actuator device = ObjectId Word8 deriving (Eq, Show)

objectId :: Word8 -> ObjectId actuator device
objectId = ObjectId

objectIdValue :: ObjectId actuator device -> Word8
objectIdValue (ObjectId value) = value

type role Command nominal nominal
data Command actuator device
    = QueueSteps !(K.Run device)
    | SetDirection !S.Direction
    | ResetClock !(C.WireTick device)
    deriving (Eq, Show)

-- This AST describes produced/consumed firmware commands. In particular,
-- constructing ResetClock is not permission to reset an active stepper.
encode :: W.Encoding -> Tags device -> ObjectId actuator device -> Command actuator device -> ByteString
encode encoding (Tags (Tag queue) (Tag direction) (Tag reset)) (ObjectId oid) command =
    B.concat (W.encodeInt32 encoding commandTag : W.encodeWord32 encoding (fromIntegral oid) : fields)
  where
    word = W.encodeWord32 encoding
    signed = W.encodeInt32 encoding
    (commandTag,fields) = case command of
        QueueSteps r -> (queue,[word (fromInteger (K.intervalTicks r)),word (fromIntegral (K.pulseCount r)),signed (fromInteger (K.incrementTicks r))])
        SetDirection d -> (direction,[word (case d of S.Forward -> 1; S.Backward -> 0)])
        ResetClock clock -> (reset,[word (C.wireValue clock)])

data Problem = IntegerFailure !W.IntegerProblem | UnknownTag !Int32
    | UnexpectedObject !Word8 !Word32 | InvalidDirection !Word32
    | InvalidRun !(NonEmpty K.CommandProblem)
    deriving (Eq, Show)

-- Decode one command for the expected object and leave following bytes intact.
-- Connection/object identity selection belongs to the caller. Reject values
-- outside this command profile instead of reproducing unchecked narrowing.
decode :: Tags device -> ObjectId actuator device -> ByteString -> Either Problem (Command actuator device,ByteString)
decode (Tags (Tag queue) (Tag direction) (Tag reset)) (ObjectId oid) bytes = do
    (commandTag,afterTag) <- signed bytes
    if commandTag `notElem` [queue,direction,reset] then Left (UnknownTag commandTag) else do
        (actualObject,afterObject) <- word afterTag
        if actualObject /= fromIntegral oid then Left (UnexpectedObject oid actualObject) else
            if commandTag == queue then do
                (interval,afterInterval) <- word afterObject
                (count,afterCount) <- word afterInterval
                (increment,rest) <- signed afterCount
                r <- first InvalidRun (K.run (toInteger interval) (fromIntegral count) (toInteger increment))
                pure (QueueSteps r,rest)
            else if commandTag == direction then do
                (d,rest) <- word afterObject
                case d of
                    0 -> Right (SetDirection S.Backward,rest)
                    1 -> Right (SetDirection S.Forward,rest)
                    _ -> Left (InvalidDirection d)
            else do
                (clock,rest) <- word afterObject
                pure (ResetClock (C.wireTick clock),rest)
  where
    word = first IntegerFailure . W.decodeWord32
    signed = first IntegerFailure . W.decodeInt32
