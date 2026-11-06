{-# LANGUAGE OverloadedStrings #-}
-- Unsolicited firmware shutdown reports; no recovery or clock-unwrapping policy.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Shutdown
    ( Tags, resolve, Event (..), Problem (..), decodeResponse ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word16,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Wire qualified as W

data Tags = Tags !Int32 !Int32 deriving (Eq,Show)
-- The raw timer word is diagnostic data, not an unwrapped device instant.
-- The reason is a dictionary identifier; it is not a fabricated description.
data Event = Shutdown !Word32 !Word16 | AlreadyShutdown !Word16 deriving (Eq,Show)
data Problem = IntegerFailure !W.IntegerProblem | InvalidReason !Word32
    | TrailingResponse !ByteString deriving (Eq,Show)

resolve :: D.Dictionary -> Either D.Problem Tags
resolve dictionary = Tags <$> D.responseId "shutdown clock=%u static_string_id=%hu" dictionary
    <*> D.responseId "is_shutdown static_string_id=%hu" dictionary

-- Other tags belong to other response owners. A malformed leading tag cannot
-- be routed, and is an error without asserting that shutdown actually occurred.
decodeResponse :: Tags -> ByteString -> Either Problem (Maybe Event)
decodeResponse (Tags shutdown already) bytes = do
    (tag,body) <- first IntegerFailure (W.decodeInt32 bytes)
    if tag /= shutdown && tag /= already then Right Nothing else do
        (constructor,reasonBody) <- if tag == shutdown
            then do
                (clock,rest) <- word body
                pure (Shutdown clock,rest)
            else pure (AlreadyShutdown,body)
        (reason,rest) <- word reasonBody
        if reason > 65535 then Left (InvalidReason reason) else pure ()
        if B.null rest then Right (Just (constructor (fromIntegral reason)))
            else Left (TrailingResponse rest)
  where
    word = first IntegerFailure . W.decodeWord32
