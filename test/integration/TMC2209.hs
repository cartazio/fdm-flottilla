{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module TMC2209 (run) where

import Control.Monad (forM_, unless)
import Control.Monad.Trans.State.Strict qualified as State
import Data.Bits
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Word (Word8, Word32)
import Fleetholm.Driver.TMC2209 qualified as Chip
import Fleetholm.Runtime.Driver.TMC2209 qualified as Driver
import Fleetholm.Backend.Klipper.TMCUART qualified as UART
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Diagnostic (Span (..), Source (..), Located (..), Report (..))
import Fleetholm.Mechanics
import Data.Text qualified as T
import Data.Text.Encoding qualified as T

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

-- Independent bit-list polynomial oracle; no production CRC/response encoder.
crc :: [Word8] -> Word8
crc bytes = foldl' advance 0 [testBit byte i | byte <- bytes, i <- [0..7]]
  where advance remainder incoming =
            (remainder `shiftL` 1) `xor` if testBit remainder 7 /= incoming then 7 else 0
reply :: Chip.Register -> Word32 -> B.ByteString
reply register value = B.pack (body ++ [crc body])
  where body = [5,255,Chip.registerNumber register] ++ [fromIntegral (value `shiftR` n) | n <- [24,16,8,0]]

data Peer = Peer
    { chopper :: Word32, count :: Word8, droppedWrites :: Int, badReads :: Int
    , extraWrites :: Bool, loseValue :: Bool, requests :: [Chip.Request]
    } deriving Show

exchange :: Chip.Request -> State.State Peer (Either String B.ByteString)
exchange request = State.state $ \peer ->
    let recorded = peer { requests = requests peer ++ [request] }
    in case request of
        Chip.Read _ register
            | badReads peer > 0 -> (Right B.empty,recorded {badReads=badReads peer-1})
            | otherwise -> (Right (reply register (case register of
                Chip.InterfaceCounter -> fromIntegral (count peer)
                Chip.ChopperConfiguration -> chopper peer)),recorded)
        Chip.WriteChopper _ value
            | droppedWrites peer > 0 -> (Right B.empty,recorded {droppedWrites=droppedWrites peer-1})
            | otherwise -> (Right B.empty,recorded
                { chopper=if loseValue peer then chopper peer else value
                , count=count peer + if extraWrites peer then 2 else 1 })

run :: IO ()
run = do
    address <- right (Chip.address 2)
    forM_ [4,255] $ \invalid -> check "TMC2209 address is two bits" (isLeft (Chip.address invalid))
    forM_ [Chip.InterfaceCounter,Chip.ChopperConfiguration] $ \register ->
        forM_ [0,1,255,0x12345678,maxBound] $ \value -> do
            let response = reply register value
            check "read response preserves all register bits" (Chip.decodeRead register response == Right value)
            forM_ [0..63] $ \index -> do
                let (byte,offset) = index `divMod` 8
                    corrupted = B.pack [if i == byte then complementBit b offset else b | (i,b) <- zip [0..] (B.unpack response)]
                check "every single-bit response corruption is rejected" (isLeft (Chip.decodeRead register corrupted))
    let initial value counter = Peer value counter 0 0 False False []
        execute mode peer = State.runState (Driver.run address exchange (Driver.configureEdges mode)) peer
    forM_ [0,1,0x10000053,0x20000053,maxBound] $ \value ->
        forM_ [Chip.RisingEdge,Chip.BothEdges] $ \mode ->
            forM_ [0,254,255] $ \counter -> do
                let (result,peer) = execute mode (initial value counter)
                    expected = case mode of Chip.RisingEdge -> clearBit value 29; Chip.BothEdges -> setBit value 29
                verified <- right result
                check "edge configuration changes only DEDGE"
                    (chopper peer == expected && (chopper peer `xor` value) .&. complement (bit 29) == 0)
                check "verified value is the actual readback" (Driver.verifiedChopper verified == expected)
                check "successful write is checked through counter and register readback"
                    (requests peer == [Chip.Read address Chip.ChopperConfiguration,Chip.Read address Chip.InterfaceCounter
                        ,Chip.WriteChopper address expected,Chip.Read address Chip.InterfaceCounter
                        ,Chip.Read address Chip.ChopperConfiguration] && count peer == counter+1)
    let writeCount peer = length [() | Chip.WriteChopper _ _ <- requests peer]
        (retried,retriedPeer) = execute Chip.BothEdges ((initial 0 255) {droppedWrites=4})
    _ <- right retried
    check "fifth write can succeed across counter rollover" (writeCount retriedPeer == 5 && count retriedPeer == 0)
    let (failed,failedPeer) = execute Chip.BothEdges ((initial 0 0) {droppedWrites=5})
    check "five unobserved writes exhaust the bounded operation" (failed == Left Driver.WriteNotObserved && writeCount failedPeer == 5)
    forM_ [1..4] $ \bad -> do
        let (result,_) = execute Chip.BothEdges ((initial 0 0) {badReads=bad})
        _ <- right result
        pure ()
    let (bad,unwritten) = execute Chip.BothEdges ((initial 0 0) {badReads=5})
    check "invalid initial reads cannot cause a write" (isLeft bad && writeCount unwritten == 0)
    let (contended,contendedPeer) = execute Chip.BothEdges ((initial 0 0) {extraWrites=True})
    check "counter movement inconsistent with exclusive access is not retried as a lost write"
        (contended == Left (Driver.CounterInterference 0 2) && writeCount contendedPeer == 1)
    let (mismatch,mismatchPeer) = execute Chip.BothEdges ((initial 0 0) {loseValue=True})
    check "counter increment alone cannot verify register contents"
        (mismatch == Left (Driver.ReadbackMismatch 0x20000000 0) && writeCount mismatchPeer == 1)
    let broken :: Chip.Request -> State.State Int (Either String B.ByteString)
        broken _ = State.state (\n -> (Left "transport failed",n+1))
        (failure,calls) = State.runState (Driver.run address broken (Driver.configureEdges Chip.BothEdges)) 0
    check "transport failure is retained and stops subsequent effects" (failure == Left (Driver.Transport "transport failed") && calls == 1)
    let lostCompletion request = do
            response <- exchange request
            pure $ case request of Chip.WriteChopper _ _ -> Left "lost completion after write"; _ -> response
        (uncertain,changed) = State.runState (Driver.run address lostCompletion (Driver.configureEdges Chip.BothEdges)) (initial 0 0)
    check "failure does not roll back an already executed write or pretend to verify it"
        (uncertain == Left (Driver.Transport "lost completion after write") && chopper changed == 0x20000000
            && count changed == 1 && length (requests changed) == 3)
    let wideCounter request = do
            response <- exchange request
            pure $ case request of Chip.Read _ Chip.InterfaceCounter -> Right (reply Chip.InterfaceCounter 256); _ -> response
        (invalidCount,untouched) = State.runState (Driver.run address wideCounter (Driver.configureEdges Chip.BothEdges)) (initial 0 0)
    check "IFCNT is checked before narrowing" (invalidCount == Left (Driver.InvalidCounter 256) && writeCount untouched == 0)
    let readPacket = Chip.encodeRequest Chip.StandardSync (Chip.Read address Chip.InterfaceCounter)
    check "read packet follows sync, node, register, CRC layout"
        (readPacket == B.pack ([5,2,2] ++ [crc [5,2,2]]))
    let writePacket = Chip.encodeRequest Chip.ExtendedSync (Chip.WriteChopper address 0x12345678)
    check "write packet uses write bit, big-endian data and CRC over the chosen sync byte"
        (writePacket == B.pack ([245,2,236,18,52,86,120] ++ [crc [245,2,236,18,52,86,120]]))
    connected address
    putStrLn "TMC2209: DEDGE preservation, bounded verified writes, IFCNT rollover, corruption and effect failures passed"

-- Bit-list oracle makes character boundaries explicit, independently of the
-- adapter's packed-integer representation. Padding in the last byte is zero.
serial :: B.ByteString -> B.ByteString
serial bytes = B.pack (groups bits)
  where
    bits = concat [[False] ++ [testBit byte i | i <- [0..7]] ++ [True] | byte <- B.unpack bytes]
    groups [] = []
    groups remaining = let (chunk,rest) = splitAt 8 remaining
        in foldl' (\n (i,on) -> if on then setBit n i else n) 0 (zip [0..7] chunk) : groups rest

referenceRequest :: Chip.Request -> B.ByteString
referenceRequest request = B.pack (body ++ [crc body])
  where
    body = case request of
        Chip.Read slave Chip.InterfaceCounter -> [245,Chip.addressNumber slave,2]
        Chip.Read slave Chip.ChopperConfiguration -> [245,Chip.addressNumber slave,108]
        Chip.WriteChopper slave value -> [245,Chip.addressNumber slave,236]
            ++ [fromIntegral (value `shiftR` n) | n <- [24,16,8,0]]

connected :: Chip.Address -> IO ()
connected address = do
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    dictionary <- right (Dictionary.parse (T.encodeUtf8
        (T.replace "\"MCU\": \"synthetic\"" "\"MCU\":\"synthetic\",\"STEPPER_STEP_BOTH_EDGE\":1" (T.decodeUtf8 bytes))))
    tags <- right (UART.resolve dictionary)
    let at = Span (Source "driver.cfg" 1) 1 20
        spec = Image.Stepper (Located at "motor") (Located at "PA0") (Located at "PA1")
            Signal.ActiveHigh Image.Normal (Located at (seconds (1/10000000)))
        uart = Image.Uart (Located at "driver-uart") (Image.SingleWire (Located at "PA3")) True
            (Located at (seconds (1/40000)))
        Report _ compiled = Image.compile at dictionary Stepper.RoundUpNominal (Config.identity 0)
            ((,) <$> Image.stepperWith Signal.SwitchableDriver spec <*> Image.uart uart)
    image <- right compiled
    let (motor,bus) = Image.bindings image
        selected = Image.signal motor
        mode = case Signal.driverMode selected of Signal.SingleEdgeMode -> Chip.RisingEdge; Signal.BothEdgeMode -> Chip.BothEdges
        throughWire request = do
            let payload = UART.encodeRequest tags bus request
                packet = referenceRequest request
                packed = serial packet
                expectedRead = case request of Chip.Read _ _ -> 10; Chip.WriteChopper _ _ -> 0
                expected = B.concat [B.pack [7,1,fromIntegral (B.length packed)],packed,B.singleton expectedRead]
            if payload /= expected then pure (Left "MCU request disagrees with independent UART bit layout") else do
                response <- exchange request
                pure $ do
                    value <- response
                    let packedReply = serial value
                        frame = B.pack [8,1,fromIntegral (B.length packedReply)] <> packedReply
                    case UART.decodeResponse tags bus request (frame <> "tail") of
                        Left problem -> Left (show problem)
                        Right (decoded,rest) | rest == "tail" -> Right decoded
                                             | otherwise -> Left "UART response consumed the next message"
        (outcome,peer) = State.runState (Driver.run address throughWire (Driver.configureEdges mode))
            (Peer 0x10000053 255 1 0 False False [])
    verified <- right outcome
    check "compiled MCU selection reaches a verified driver register through UART payloads"
        (Signal.edge selected == Stepper.BothEdges && Driver.verifiedChopper verified == 0x30000053
            && chopper peer == 0x30000053 && count peer == 0)
    let request = Chip.Read address Chip.InterfaceCounter
        packet = serial (reply Chip.InterfaceCounter 0)
        response = B.pack [8,1,10] <> packet
    check "UART binding comes from the shared object allocator" (UART.busNumber bus == 1)
    check "image contains independently specified single-wire UART setup at 40 kbaud"
        (case Image.creation image of [_,_,body,_] -> Wire.payloadBytes body == B.pack [9,1,3,1,3,130,44]; _ -> False)
    forM_ [0..B.length response-1] $ \n -> check "truncated MCU UART response rejected"
        (isLeft (UART.decodeResponse tags bus request (B.take n response)))
    check "wrong UART object cannot satisfy this exchange"
        (isLeft (UART.decodeResponse tags bus request (B.pack [8,4,10] <> packet)))
    check "UART response rejects an object number before narrowing to a byte"
        (UART.decodeResponse tags bus request (B.singleton 8 <> Wire.encodeWord32 Wire.NativeBits 257 <> B.singleton 0)
            == Left (UART.InvalidBus 257))
    forM_ [0..79] $ \index -> do
        let (byte,offset) = index `divMod` 8
            damaged = B.pack [if i == byte then complementBit b offset else b | (i,b) <- zip [0..] (B.unpack packet)]
        -- Every character's start and stop bit is tested below separately.
        check "damaged framing or data cannot verify a register reply"
            (case UART.decodeResponse tags bus request (B.pack [8,1,10] <> damaged) of
                Left _ -> True
                Right (raw,_) -> isLeft (Chip.decodeRead Chip.InterfaceCounter raw))
    forM_ [10*i+j | i <- [0..7],j <- [0,9]] $ \index -> do
        let (byte,offset) = index `divMod` 8
            damaged = B.pack [if i == byte then complementBit b offset else b | (i,b) <- zip [0..] (B.unpack packet)]
        check "UART character framing is validated before register decoding"
            (isLeft (UART.decodeResponse tags bus request (B.pack [8,1,10] <> damaged)))
