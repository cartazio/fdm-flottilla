-- Bootstrap messages available before the firmware dictionary is known.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Identify
    ( Request (..), Response (..), Problem (..), encodeRequest, decodeRequest, encodeResponse, decodeResponse ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import Fleetholm.Backend.Klipper.Wire qualified as W

data Request = Request !Word32 !Word8 deriving (Eq, Show)
data Response = Response !Word32 !ByteString deriving (Eq, Show)
data Problem = IntegerFailure !W.IntegerProblem | UnexpectedTag !Int32
    | InvalidCount !Word32 | MissingLength | TruncatedData !Int !Int | DataTooLong !Int
    deriving (Eq, Show)

encodeRequest :: Request -> ByteString
encodeRequest (Request offset count) = B.concat
    [W.encodeInt32 W.NativeBits 1,W.encodeWord32 W.NativeBits offset,W.encodeWord32 W.NativeBits (fromIntegral count)]

decodeRequest :: ByteString -> Either Problem (Request,ByteString)
decodeRequest bytes = do
    afterTag <- tag 1 bytes
    (offset,afterOffset) <- first IntegerFailure (W.decodeWord32 afterTag)
    (count,rest) <- first IntegerFailure (W.decodeWord32 afterOffset)
    if count > 255 then Left (InvalidCount count) else Right (Request offset (fromIntegral count),rest)

-- Buffer length is one raw byte; count=%c in a request instead uses an integer
-- encoding. Data is arbitrary binary, including zeros and non-UTF-8 bytes.
encodeResponse :: Response -> Either Problem ByteString
encodeResponse (Response offset bytes)
    | B.length bytes > 255 = Left (DataTooLong (B.length bytes))
    | otherwise = Right (B.concat [W.encodeInt32 W.NativeBits 0,W.encodeWord32 W.NativeBits offset,
        B.singleton (fromIntegral (B.length bytes)),bytes])

decodeResponse :: ByteString -> Either Problem (Response,ByteString)
decodeResponse bytes = do
    afterTag <- tag 0 bytes
    (offset,afterOffset) <- first IntegerFailure (W.decodeWord32 afterTag)
    case B.uncons afterOffset of
        Nothing -> Left MissingLength
        Just (size,body)
            | B.length body < fromIntegral size -> Left (TruncatedData (fromIntegral size) (B.length body))
            | otherwise -> let (chunk,rest) = B.splitAt (fromIntegral size) body
                           in Right (Response offset chunk,rest)

tag :: Int32 -> ByteString -> Either Problem ByteString
tag expected bytes = do
    (actual,rest) <- first IntegerFailure (W.decodeInt32 bytes)
    if actual == expected then Right rest else Left (UnexpectedTag actual)
