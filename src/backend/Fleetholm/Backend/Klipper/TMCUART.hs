{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Klipper's bit-packed UART exchange adapter; bus creation is separate.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.TMCUART
    ( Tags, resolve, Bus, bus, busNumber, encodeRequest, decodeResponse, Problem (..) ) where

import Data.Bifunctor (first)
import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8, Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Driver.TMC2209 qualified as Chip

type role Tags nominal
data Tags device = Tags !Int32 !Int32 deriving (Eq,Show)
type role Bus nominal
newtype Bus device = Bus Word8 deriving (Eq,Show)
-- This identifies an already-configured config_tmcuart object. It is not proof
-- of allocation, pin ownership, baud-rate admission or connection readiness.
bus :: Word8 -> Bus device
bus = Bus
busNumber :: Bus device -> Word8
busNumber (Bus number) = number
resolve :: D.Dictionary -> Either D.Problem (Tags device)
resolve dictionary = Tags <$> D.commandId "tmcuart_send oid=%c write=%*s read=%c" dictionary
    <*> D.responseId "tmcuart_response oid=%c read=%*s" dictionary

data Problem = IntegerFailure !W.IntegerProblem | UnexpectedTag !Int32 | UnexpectedBus !Word32
    | MissingLength | TruncatedData !Int !Int | ResponseLength !Int !Int
    | CharacterFraming !Int deriving (Eq,Show)

encodeRequest :: Tags device -> Bus device -> Chip.Request -> ByteString
encodeRequest (Tags tag _) target request = B.concat
    [ W.encodeInt32 W.NativeBits tag, W.encodeWord32 W.NativeBits (fromIntegral (busNumber target))
    , B.singleton (fromIntegral (B.length packed)),packed
    , W.encodeWord32 W.NativeBits (fromIntegral (responseSize request)) ]
  where packed = serial (Chip.encodeRequest Chip.ExtendedSync request)

responseSize :: Chip.Request -> Int
responseSize (Chip.Read _ _) = 10
responseSize (Chip.WriteChopper _ _) = 0

-- Four/eight UART characters become five/ten firmware bytes. Integers here
-- hold at most 80 exact protocol bits, not a physical arithmetic model.
serial :: ByteString -> ByteString
serial bytes = B.pack [fromInteger (packed `shiftR` n) | n <- [0,8..10*B.length bytes-1]]
  where packed = B.foldr (\byte rest -> (rest `shiftL` 10) .|. (fromIntegral byte `shiftL` 1) .|. 0x200) (0 :: Integer) bytes

decodeResponse :: Tags device -> Bus device -> Chip.Request -> ByteString -> Either Problem (ByteString,ByteString)
decodeResponse (Tags _ expected) target request bytes = do
    (tag,afterTag) <- first IntegerFailure (W.decodeInt32 bytes)
    if tag /= expected then Left (UnexpectedTag tag) else pure ()
    (oid,afterObject) <- first IntegerFailure (W.decodeWord32 afterTag)
    if oid /= fromIntegral (busNumber target) then Left (UnexpectedBus oid) else pure ()
    (size,body) <- maybe (Left MissingLength) Right (B.uncons afterObject)
    let count = fromIntegral size
    if B.length body < count then Left (TruncatedData count (B.length body)) else pure ()
    if count /= responseSize request then Left (ResponseLength (responseSize request) count) else pure ()
    let (packed,rest) = B.splitAt count body
    raw <- if count == 0 then Right B.empty else deserialize packed
    pure (raw,rest)

-- The full response occupies exactly eight 8N1 characters, with no padding.
-- Validate start/stop bits before the driver validates header/register/CRC.
deserialize :: ByteString -> Either Problem ByteString
deserialize bytes = B.pack <$> traverse character [0..7]
  where
    packed = B.foldr (\byte rest -> rest `shiftL` 8 .|. fromIntegral byte) (0 :: Integer) bytes
    character i
        | testBit packed (10*i) || not (testBit packed (10*i+9)) = Left (CharacterFraming i)
        | otherwise = Right (fromInteger (packed `shiftR` (10*i+1)))
