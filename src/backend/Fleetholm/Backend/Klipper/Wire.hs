-- Provisional Klipper wire codecs. Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Wire
    ( Encoding (..), encodeWord32, encodeInt32, decodeWord32, decodeInt32, IntegerProblem (..)
    , Sequence, sequenceNumber, sequenceValue, nextSequence
    , Payload, emptyPayload, payload, payloadBytes, Frame, frame, frameSequence, framePayload
    , encodeFrame, decodeFrame, crc16, FrameProblem (..)
    ) where

import Data.Bits ((.&.), (.|.), shiftL, shiftR, xor)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word8, Word16, Word32)

data Encoding = NativeBits | PythonInteger deriving (Eq, Show)

encodeWord32 :: Encoding -> Word32 -> ByteString
encodeWord32 NativeBits w = vlq (toInteger (fromIntegral w :: Int32)) (toInteger w)
encodeWord32 PythonInteger w = vlq (toInteger w) (toInteger w)

encodeInt32 :: Encoding -> Int32 -> ByteString
encodeInt32 NativeBits n = vlq (toInteger n) (toInteger (fromIntegral n :: Word32))
encodeInt32 PythonInteger n = vlq (toInteger n) (toInteger n)

-- Both existing encoders use the same group-count thresholds, but differ in
-- the logical value used for choosing groups and in five-byte sign extension.
vlq :: Integer -> Integer -> ByteString
vlq selection bits = B.pack [group shift | shift <- reverse [0,7..7*(groups-1)]]
  where
    groups = choose 1
    choose n | n == 5 = n
             | selection >= negate bound && selection < 3*bound = n
             | otherwise = choose (n+1)
      where bound = 1 `shiftL` (7*n-2)
    group shift = fromInteger ((bits `shiftR` shift) .&. 127) .|. if shift == 0 then 0 else 128

data IntegerProblem = TruncatedInteger | IntegerTooLong | IntegerOutOfRange !Integer deriving (Eq, Show)

-- Decode at most five groups into an Integer before checking the admissible
-- signed/unsigned 32-bit union. Accept representable non-minimal encodings and
-- both existing writers; do not reproduce C overflow for arbitrary wider input.
decodeWord32 :: ByteString -> Either IntegerProblem (Word32,ByteString)
decodeWord32 = loop 0 0
  where
    loop n previous input = case B.uncons input of
        Nothing -> Left TruncatedInteger
        Just (byte,rest) ->
            let low = toInteger (byte .&. 127)
                value | n == 0 = if low >= 96 then low-128 else low
                      | otherwise = previous*128+low
            in if byte .&. 128 == 0
                then if value >= -2147483648 && value <= 4294967295
                    then Right (fromInteger value,rest)
                    else Left (IntegerOutOfRange value)
                else if n == (4 :: Int) then Left IntegerTooLong else loop (n+1) value rest

decodeInt32 :: ByteString -> Either IntegerProblem (Int32,ByteString)
decodeInt32 bytes = do
    (bits,rest) <- decodeWord32 bytes
    pure (fromIntegral bits,rest)

newtype Sequence = Sequence Word8 deriving (Eq, Show)
newtype Payload = Payload ByteString deriving (Eq, Show)
data Frame = Frame !Sequence !Payload deriving (Eq, Show)
data FrameProblem = InvalidSequence !Word8 | PayloadTooLong !Int
    | NeedFrameBytes !Int !Int | InvalidLength !Word8 | InvalidDestination !Word8
    | InvalidSync !Word8 | ChecksumMismatch !Word16 !Word16
    deriving (Eq, Show)

sequenceNumber :: Word8 -> Either FrameProblem Sequence
sequenceNumber n | n <= 15 = Right (Sequence n)
                 | otherwise = Left (InvalidSequence n)

sequenceValue :: Sequence -> Word8
sequenceValue (Sequence n) = n

nextSequence :: Sequence -> Sequence
nextSequence (Sequence n) = Sequence ((n+1) .&. 15)

payload :: ByteString -> Either FrameProblem Payload
payload bytes | B.length bytes <= 59 = Right (Payload bytes)
              | otherwise = Left (PayloadTooLong (B.length bytes))

emptyPayload :: Payload
emptyPayload = Payload B.empty

payloadBytes :: Payload -> ByteString
payloadBytes (Payload bytes) = bytes

frame :: Sequence -> Payload -> Frame
frame = Frame

frameSequence :: Frame -> Sequence
frameSequence (Frame s _) = s

framePayload :: Frame -> Payload
framePayload (Frame _ p) = p

crc16 :: ByteString -> Word16
crc16 = B.foldl' step 65535
  where
    step crc byte = ((b `shiftL` 8) .|. (crc `shiftR` 8)) `xor` (b `shiftR` 4) `xor` (b `shiftL` 3)
      where
        a = fromIntegral byte `xor` (crc .&. 255)
        b = a `xor` ((a .&. 15) `shiftL` 4)

encodeFrame :: Frame -> ByteString
encodeFrame (Frame (Sequence s) (Payload bytes)) = prefix <> B.pack [fromIntegral (crc `shiftR` 8),fromIntegral crc,126]
  where
    prefix = B.pack [fromIntegral (B.length bytes+5),16 .|. s] <> bytes
    crc = crc16 prefix

-- Parse one frame, leaving subsequent bytes untouched. This is a bounded
-- parser, not stream resynchronization, acknowledgement or retransmission.
-- Once the complete candidate frame is present, independent trailer/header
-- errors accumulate. Incomplete input never triggers out-of-bounds indexing.
decodeFrame :: ByteString -> Either (NonEmpty FrameProblem) (Frame,ByteString)
decodeFrame input = case B.uncons input of
    Nothing -> Left (NeedFrameBytes 1 0 :| [])
    Just (size,_)
        | size < 5 || size > 64 -> Left (InvalidLength size :| [])
        | B.length input < fromIntegral size -> Left (NeedFrameBytes (fromIntegral size) (B.length input) :| [])
        | otherwise ->
            let len = fromIntegral size
                (packet,rest) = B.splitAt len input
                seqByte = B.index packet 1
                sync = B.index packet (len-1)
                observed = (fromIntegral (B.index packet (len-3)) `shiftL` 8) .|. fromIntegral (B.index packet (len-2))
                expected = crc16 (B.take (len-3) packet)
                faults = [InvalidDestination seqByte | seqByte .&. 240 /= 16]
                    ++ [InvalidSync sync | sync /= 126]
                    ++ [ChecksumMismatch expected observed | expected /= observed]
            in case faults of
                p:ps -> Left (p :| ps)
                [] -> Right (Frame (Sequence (seqByte .&. 15)) (Payload (B.take (len-5) (B.drop 2 packet))),rest)
