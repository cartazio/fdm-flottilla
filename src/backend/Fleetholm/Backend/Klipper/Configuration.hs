{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Firmware configuration control messages, distinct from the host machine model.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Configuration
    ( Tags, resolve, Identity, identity, identityWord, Command (..), Status (..)
    , Problem (..), encodeCommand, decodeCommand, encodeStatus, decodeStatus
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Text (Text)
import Data.Word (Word8,Word16,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Wire qualified as W

type role Tags nominal
data Tags device = Tags !Int32 !Int32 !Int32 !Int32 deriving (Eq,Show)

-- The MCU stores this host-supplied value; it does not hash the received setup
-- commands. Equality alone is not evidence that physical configuration agrees.
-- Construction of Klipper's textual CRC or another identity policy is separate.
newtype Identity = Identity Word32 deriving (Eq,Show)
identity :: Word32 -> Identity
identity = Identity
identityWord :: Identity -> Word32
identityWord (Identity value) = value

data Command = GetConfig | AllocateOids !Word8 | FinalizeConfig !Identity deriving (Eq,Show)
data Status = Status
    { configured :: !Bool, configurationIdentity :: !Identity
    , shutdown :: !Bool, moveCount :: !Word16
    } deriving (Eq,Show)

data Problem = IntegerFailure !W.IntegerProblem | UnexpectedCommand !Int32 | UnexpectedResponse !Int32
    | ValueOutOfRange !Text !Word32 | InvalidBoolean !Text !Word32 deriving (Eq,Show)

resolve :: D.Dictionary -> Either D.Problem (Tags device)
resolve dictionary = Tags
    <$> D.commandId "get_config" dictionary
    <*> D.commandId "allocate_oids count=%c" dictionary
    <*> D.commandId "finalize_config crc=%u" dictionary
    <*> D.responseId "config is_config=%c crc=%u is_shutdown=%c move_count=%hu" dictionary

encodeCommand :: Tags device -> Command -> ByteString
encodeCommand (Tags query allocate finalize _) command = case command of
    GetConfig -> tag query
    AllocateOids count -> tag allocate <> encodeWord (fromIntegral count)
    FinalizeConfig value -> tag finalize <> encodeWord (identityWord value)
  where
    tag = W.encodeInt32 W.NativeBits
    encodeWord = W.encodeWord32 W.NativeBits

decodeCommand :: Tags device -> ByteString -> Either Problem (Command,ByteString)
decodeCommand (Tags query allocate finalize _) bytes = do
    (tag,rest) <- first IntegerFailure (W.decodeInt32 bytes)
    if tag == query then Right (GetConfig,rest)
    else if tag == allocate then do
        (count,afterCount) <- bounded "count" 255 rest
        pure (AllocateOids (fromIntegral count),afterCount)
    else if tag == finalize then do
        (value,afterValue) <- word rest
        pure (FinalizeConfig (Identity value),afterValue)
    else Left (UnexpectedCommand tag)

encodeStatus :: Tags device -> Status -> ByteString
encodeStatus (Tags _ _ _ tag) (Status ready value stopped count) = B.concat
    [W.encodeInt32 W.NativeBits tag,W.encodeWord32 W.NativeBits (if ready then 1 else 0)
    ,W.encodeWord32 W.NativeBits (identityWord value),W.encodeWord32 W.NativeBits (if stopped then 1 else 0)
    ,W.encodeWord32 W.NativeBits (fromIntegral count)]

decodeStatus :: Tags device -> ByteString -> Either Problem (Status,ByteString)
decodeStatus (Tags _ _ _ expected) bytes = do
    (tag,afterTag) <- first IntegerFailure (W.decodeInt32 bytes)
    if tag /= expected then Left (UnexpectedResponse tag) else do
        (ready,afterReady) <- boolean "is_config" afterTag
        (value,afterValue) <- word afterReady
        (stopped,afterStopped) <- boolean "is_shutdown" afterValue
        (count,rest) <- bounded "move_count" 65535 afterStopped
        pure (Status ready (Identity value) stopped (fromIntegral count),rest)

word :: ByteString -> Either Problem (Word32,ByteString)
word = first IntegerFailure . W.decodeWord32

bounded :: Text -> Word32 -> ByteString -> Either Problem (Word32,ByteString)
bounded name limit bytes = do
    decoded@(value,_) <- word bytes
    if value > limit then Left (ValueOutOfRange name value) else Right decoded

boolean :: Text -> ByteString -> Either Problem (Bool,ByteString)
boolean name bytes = do
    (value,rest) <- word bytes
    case value of
        0 -> Right (False,rest)
        1 -> Right (True,rest)
        _ -> Left (InvalidBoolean name value)
