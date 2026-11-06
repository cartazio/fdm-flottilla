-- TMC2209 register datagrams, independent of Klipper transport framing.
-- Author: Carter Schonwald
module Fleetholm.Driver.TMC2209
    ( Address, address, addressNumber, Register (..), registerNumber
    , Request (..), Synchronization (..), encodeRequest, decodeRead, crc8
    , StepMode (..), withStepMode, Problem (..)
    ) where

import Data.Bits
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Word (Word8, Word32)

newtype Address = Address Word8 deriving (Eq,Show)
data Register = InterfaceCounter | ChopperConfiguration deriving (Eq,Show)
-- The write vocabulary deliberately contains only an ordinary, repeatable
-- register assignment. OTP programming and write-to-clear registers do not
-- acquire these retry semantics merely because they share a UART.
data Request = Read !Address !Register | WriteChopper !Address !Word32 deriving (Eq,Show)
data Synchronization = StandardSync | ExtendedSync deriving (Eq,Show)
data StepMode = RisingEdge | BothEdges deriving (Eq,Show)
data Problem = InvalidAddress !Word8 | ReplyLength !Int | ReplyHeader !ByteString
    | ReplyCRC !Word8 !Word8 deriving (Eq,Show)

address :: Word8 -> Either Problem Address
address n | n <= 3 = Right (Address n)
          | otherwise = Left (InvalidAddress n)
addressNumber :: Address -> Word8
addressNumber (Address n) = n
registerNumber :: Register -> Word8
registerNumber InterfaceCounter = 0x02
registerNumber ChopperConfiguration = 0x6c

withStepMode :: StepMode -> Word32 -> Word32
withStepMode RisingEdge value = clearBit value 29
withStepMode BothEdges value = setBit value 29

-- CRC8-ATM, incoming bits LSB first. The sync byte's reserved high nibble
-- is ignored for synchronization but still participates in the checksum.
crc8 :: ByteString -> Word8
crc8 = B.foldl' byte 0
  where
    byte previous input = foldl' (step input) previous [0..7]
    step input previous n = (previous `shiftL` 1)
        `xor` if testBit previous 7 /= testBit input n then 0x07 else 0

encodeRequest :: Synchronization -> Request -> ByteString
encodeRequest synchronization request = body `B.snoc` crc8 body
  where
    sync = case synchronization of StandardSync -> 0x05; ExtendedSync -> 0xf5
    body = B.pack $ case request of
        Read slave register -> [sync,addressNumber slave,registerNumber register]
        WriteChopper slave value -> [sync,addressNumber slave,0xec]
            ++ [fromIntegral (value `shiftR` n) | n <- [24,16,8,0]]

-- A read reply addresses the host (0xff), not the node that was queried.
-- Consequently the embedding exchange owner must correlate and serialize
-- requests; the datagram alone cannot establish the responding node's identity.
decodeRead :: Register -> ByteString -> Either Problem Word32
decodeRead register bytes
    | B.length bytes /= 8 = Left (ReplyLength (B.length bytes))
    | B.take 3 bytes /= B.pack [0x05,0xff,registerNumber register] = Left (ReplyHeader (B.take 3 bytes))
    | expected /= actual = Left (ReplyCRC expected actual)
    | otherwise = Right (B.foldl' (\value byte -> value `shiftL` 8 .|. fromIntegral byte) 0 (B.take 4 (B.drop 3 bytes)))
  where
    expected = crc8 (B.take 7 bytes)
    actual = B.last bytes
