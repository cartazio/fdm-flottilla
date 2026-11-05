-- Author: Carter Schonwald
module WireLaws (run) where
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Motion.Steps qualified as Steps
import Control.Monad (forM_, unless)
import Data.Bits (xor, shiftL)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Int (Int32)
import Data.List (isPrefixOf)
import Data.List.NonEmpty qualified as NE
import Data.Word (Word8, Word32)
import Text.Read (readMaybe)

data Device
data Motor

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    let native = W.encodeWord32 W.NativeBits maxBound
        python = W.encodeWord32 W.PythonInteger maxBound
    check "existing integer writer choices stay distinct" (native == B.pack [127] && python == B.pack [143,255,255,255,127])
    check "both representations recover the same bits"
        (W.decodeWord32 native == Right (maxBound,B.empty) && W.decodeWord32 python == Right (maxBound,B.empty))
    sequence' <- right (W.sequenceNumber 15)
    payload <- right (W.payload B.empty)
    let frame = W.frame sequence' payload
    check "empty payload frame roundtrip" (W.decodeFrame (W.encodeFrame frame) == Right (frame,B.empty))
    scalars <- fixture "research/generated/wire_integer_reference_v1_20261105T024629NYC_428a25635917.txt"
    forM_ scalars scalar
    frames <- fixture "research/generated/wire_frame_reference_v1_20261105T024629NYC_546fc93006e1.txt"
    forM_ frames frameReference
    check "wire reference corpus complete" (length scalars == 237 && length frames == 960)
    let mismatches = length [() | (n,_,_,observed) <- scalars, observed /= toInteger (fromInteger n :: Int32)]
    check "actual Python signed-parser discrepancies retained" (mismatches > 0)
    malformed
    commands
    putStrLn ("wire: 237 native/Python scalar cases, 960 native frames, truncations, corruptions and typed command pipeline passed; signed-parser discrepancies=" ++ show mismatches)

fixture :: Read a => FilePath -> IO [a]
fixture path = readFile path >>= traverse (maybe (fail ("invalid wire fixture: " ++ path)) pure . readMaybe)
    . filter (not . isPrefixOf "#") . lines

scalar :: (Integer,[Word8],[Word8],Integer) -> IO ()
scalar (n,native,python,_) = do
    let bits = fromInteger n :: Word32
        signed = fromInteger n :: Int32
        suffix = B.pack [12,34,56]
    check "native scalar bytes" (W.encodeWord32 W.NativeBits bits == B.pack native
        && W.encodeInt32 W.NativeBits signed == B.pack native)
    check "Python logical integer bytes"
        ((if n < 0 then W.encodeInt32 W.PythonInteger signed else W.encodeWord32 W.PythonInteger bits) == B.pack python)
    forM_ [B.pack native,B.pack python] $ \encoded -> do
        check "reference scalar bits and suffix" (W.decodeWord32 (encoded <> suffix) == Right (bits,suffix)
            && W.decodeInt32 (encoded <> suffix) == Right (signed,suffix))
        forM_ [0..B.length encoded-1] $ \len ->
            check "every scalar proper prefix is truncated" (W.decodeWord32 (B.take len encoded) == Left W.TruncatedInteger)
    forM_ [W.NativeBits,W.PythonInteger] $ \encoding -> do
        check "unsigned roundtrip" (W.decodeWord32 (W.encodeWord32 encoding bits <> suffix) == Right (bits,suffix))
        check "signed roundtrip" (W.decodeInt32 (W.encodeInt32 encoding signed <> suffix) == Right (signed,suffix))

frameReference :: (Word8,[Word8],[Word8]) -> IO ()
frameReference (seqValue,bytes,reference) = do
    seqNumber <- right (W.sequenceNumber seqValue)
    contents <- right (W.payload (B.pack bytes))
    let packet = W.frame seqNumber contents
        encoded = B.pack reference
        suffix = B.pack [222,173]
    check "native frame bytes and CRC" (W.encodeFrame packet == encoded)
    check "frame decode preserves suffix" (W.decodeFrame (encoded <> suffix) == Right (packet,suffix))
    check "sequence wraps modulo sixteen" (W.sequenceValue (W.nextSequence seqNumber) == (seqValue+1) `mod` 16)
    forM_ [0..B.length encoded-1] $ \len ->
        check "every frame proper prefix is incomplete" (case W.decodeFrame (B.take len encoded) of
            Left problems -> case NE.toList problems of [W.NeedFrameBytes _ actual] -> actual == len; _ -> False
            Right _ -> False)
    -- Check every single-bit corruption at both framing size limits, all sequences.
    if length bytes `elem` [0,59] then
        forM_ [0..B.length encoded-1] $ \index -> forM_ [0..7] $ \bit -> do
            let damaged = replace index (B.index encoded index `xor` (1 `shiftL` bit)) encoded
            check "single-bit frame corruption rejected" (isLeft (W.decodeFrame damaged))
    else pure ()

replace :: Int -> Word8 -> B.ByteString -> B.ByteString
replace index byte bytes = B.take index bytes <> B.singleton byte <> B.drop (index+1) bytes

malformed :: IO ()
malformed = do
    check "nonminimal but representable integer accepted" (W.decodeWord32 (B.pack [128,0]) == Right (0,B.empty))
    check "continuation past five groups rejected" (W.decodeWord32 (B.replicate 6 128) == Left W.IntegerTooLong)
    check "positive integer overflow rejected" (W.decodeWord32 (B.pack [144,128,128,128,0]) == Left (W.IntegerOutOfRange 4294967296))
    check "negative integer overflow rejected" (W.decodeWord32 (B.pack [247,255,255,255,127]) == Left (W.IntegerOutOfRange (-2147483649)))
    check "sequence construction bounded" (W.sequenceNumber 16 == Left (W.InvalidSequence 16))
    check "payload construction bounded" (W.payload (B.replicate 60 0) == Left (W.PayloadTooLong 60))
    seqNumber <- right (W.sequenceNumber 0)
    contents <- right (W.payload B.empty)
    let packet = W.encodeFrame (W.frame seqNumber contents)
        damaged = replace 4 0 (replace 1 0 packet)
    check "independent frame errors accumulate" (case W.decodeFrame damaged of
        Left problems -> case NE.toList problems of
            [W.InvalidDestination 0,W.InvalidSync 0,W.ChecksumMismatch _ _] -> True
            _ -> False
        Right _ -> False)
    forM_ [0,4,65,255] $ \size ->
        check "invalid frame size rejected" (W.decodeFrame (B.singleton size) == Left (W.InvalidLength size NE.:| []))

commands :: IO ()
commands = do
    dictionary <- right (S.tags (S.tag (-1)) (S.tag 2) (S.tag 3) :: Either S.TagProblem (S.Tags Device))
    let object = S.objectId 42 :: S.ObjectId Motor Device
        suffix = B.pack [11,22]
    check "duplicate dictionary tags rejected"
        (isLeft (S.tags (S.tag 1) (S.tag 1) (S.tag 3) :: Either S.TagProblem (S.Tags Device)))
    runs <- traverse (\(i,n,a) -> right (K.run i n a))
        [(1000,100,-1),(1,65535,32767),(2147483647,1,0),(32769,2,-32768)]
    let cases = map S.QueueSteps runs ++ [S.SetDirection Steps.Forward,S.SetDirection Steps.Backward,S.ResetClock (C.wireTick maxBound)]
    forM_ [W.NativeBits,W.PythonInteger] $ \encoding -> do
        forM_ cases $ \command -> do
            let bytes = S.encode encoding dictionary object command
            check "typed command roundtrip and suffix" (S.decode dictionary object (bytes <> suffix) == Right (command,suffix))
            forM_ [0..B.length bytes-1] $ \len ->
                check "truncated command rejected" (isLeft (S.decode dictionary object (B.take len bytes)))
        let wrongObject = S.encode encoding dictionary (S.objectId 43) (S.SetDirection Steps.Forward)
            fields = B.concat . map (W.encodeInt32 encoding)
        check "wrong object rejected" (S.decode dictionary object wrongObject == Left (S.UnexpectedObject 42 43))
        check "unknown command rejected" (S.decode dictionary object (fields [7,42]) == Left (S.UnknownTag 7))
        check "nonboolean direction rejected" (S.decode dictionary object (fields [2,42,2]) == Left (S.InvalidDirection 2))
        check "invalid run rejected" (case S.decode dictionary object (fields [-1,42,0,0,32768]) of
            Left (S.InvalidRun faults) -> NE.toList faults == [K.CountOutsideRange,K.IncrementOutsideRange,K.IntervalOutsideRange]
            _ -> False)
        -- Cross the compression/command/frame boundaries and recover all pulse times.
        tolerance <- right (K.maxEarlyTicks 0)
        let times = [1000,2001,3003,4006]
            requests = [P.request (C.tick t) Steps.Forward () :: P.Request Motor Device () | t <- times]
        chunks <- right (K.compress K.LatestEnd tolerance (C.tick 0) requests)
        let commandBytes = B.concat [S.encode encoding dictionary object (S.QueueSteps (K.command chunk)) | chunk <- chunks]
        contents <- right (W.payload commandBytes)
        sequence' <- right (W.sequenceNumber 15)
        (decodedFrame,rest) <- right (W.decodeFrame (W.encodeFrame (W.frame sequence' contents) <> suffix))
        check "pipeline frame suffix" (rest == suffix)
        (decodedRun,afterRun) <- right (S.decode dictionary object (W.payloadBytes (W.framePayload decodedFrame)))
        check "compression through bytes preserves pulse ticks" (case decodedRun of
            S.QueueSteps r -> map C.tickCount (NE.toList (K.expand (C.tick 0) r)) == times && B.null afterRun
            _ -> False)
