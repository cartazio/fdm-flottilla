{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE StandaloneDeriving #-}
-- Typed firmware timer queries; no clock estimator or rollover policy.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Clock
    ( Query (..), Tags, resolve, encodeRequest, decodeResponse, Problem (..) ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C

type role Query nominal nominal
data Query device value where
    Uptime :: Query device (C.Tick device)
    Counter :: Query device (C.WireTick device)
deriving instance Eq (Query device value)
deriving instance Show (Query device value)

type role Tags nominal nominal
data Tags device value = Tags !(Query device value) !Int32 !Int32 deriving (Eq,Show)
data Problem = IntegerFailure !W.IntegerProblem | UnexpectedResponse !Int32
    | TrailingResponse !ByteString deriving (Eq,Show)

resolve :: Query device value -> D.Dictionary -> Either D.Problem (Tags device value)
resolve query dictionary = case query of
    Uptime -> tags "get_uptime" "uptime high=%u clock=%u"
    Counter -> tags "get_clock" "clock clock=%u"
  where
    tags command response = Tags query <$> D.commandId command dictionary <*> D.responseId response dictionary

encodeRequest :: Tags device value -> ByteString
encodeRequest (Tags _ command _) = W.encodeInt32 W.NativeBits command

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
        if B.null rest then Right value else Left (TrailingResponse rest)
  where
    word = first IntegerFailure . W.decodeWord32
