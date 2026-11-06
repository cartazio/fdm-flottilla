{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Identify (run) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Either (isLeft)
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Configuration qualified as Configuration
import Fleetholm.Backend.Klipper.Identify qualified as Codec
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as Clock
import Fleetholm.Mechanics
import Fleetholm.Runtime.Identify qualified as Identify
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Stream qualified as Stream
import Fleetholm.Runtime.Transmission qualified as Transmission
import IdentifyExchange qualified

data Connection
data Device
data Motor
type Session = Connection.Session Connection Device String

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    IdentifyExchange.run
    forM_ [0,96,16384,maxBound] $ \offset -> do
        let request = Codec.Request offset 40
            response = Codec.Response offset (B.pack [0,255,128,1])
        check "identify request preserves uint32 offset and suffix"
            (Codec.decodeRequest (Codec.encodeRequest request <> "tail") == Right (request,"tail"))
        encoded <- right (Codec.encodeResponse response)
        check "identify response treats data as bytes and preserves suffix"
            (Codec.decodeResponse (encoded <> "tail") == Right (response,"tail"))
        forM_ [0 .. B.length encoded-1] $ \size ->
            check "truncated identify response is rejected" (isLeft (Codec.decodeResponse (B.take size encoded)))
    check "bootstrap identify command has fixed tag one" (Codec.encodeRequest (Codec.Request 0 40) == B.pack [1,0,40])
    long <- right (Codec.encodeResponse (Codec.Response 0 (B.replicate 128 0xff)))
    check "response length is a raw byte, not a variable-length integer" (B.take 3 long == B.pack [0,0,128])
    check "response buffers cannot exceed their one-byte length" (isLeft (Codec.encodeResponse (Codec.Response 0 (B.replicate 256 0))))
    check "request count cannot narrow an oversized integer"
        (isLeft (Codec.decodeRequest (B.pack [1,0] <> Wire.encodeWord32 Wire.NativeBits 256)))
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    let compressed = L.toStrict (Zlib.compress (L.fromStrict bytes))
    dictionary <- right (Dictionary.parse bytes)
    forM_ [1..40] $ \size -> do
        collected <- right (collect size compressed)
        check "dictionary collection is independent of response chunk boundaries" (Identify.result collected == Just dictionary)
    short <- right (Identify.receive (Codec.Response 0 (B.take 7 compressed)) Identify.start)
    check "short nonempty response is progress, not termination"
        (Identify.request short == Just (Codec.Request 7 40) && Identify.result short == Nothing)
    mismatched <- right (Identify.receive (Codec.Response 4 "wrong") Identify.start)
    check "out-of-order response cannot advance collection" (mismatched == Identify.start)
    first <- right (Identify.receive (Codec.Response 0 (B.take 40 compressed)) Identify.start)
    duplicated <- right (Identify.receive (Codec.Response 0 (B.take 40 compressed)) first)
    check "duplicate response cannot append data twice" (duplicated == first)
    check "response larger than requested count is rejected"
        (isLeft (Identify.receive (Codec.Response 0 (B.replicate 41 0)) Identify.start))
    check "empty transfer cannot become a dictionary" (isLeft (Identify.receive (Codec.Response 0 B.empty) Identify.start))
    capacity <- right (Reliable.limits 1 128)
    initialSequence <- right (Wire.sequenceNumber 14)
    baud <- right (Transmission.bitRate 250000)
    timing <- right (RoundTrip.config RoundTrip.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    session <- right (Connection.start capacity initialSequence baud timing (host 0) (host 5)) :: IO Session
    forM_ [1,5] $ \dropped -> do
        (settled,requests) <- exchange compressed 14 dropped 0 (host 0) session
        check "identify response stream hands off the exact dictionary" (Connection.dictionary settled == Just dictionary)
        check "completed exchange has no wake" (Connection.nextWake settled == Nothing)
        check "transfer crosses a sequence wrap and settles frame ownership"
            (requests == (B.length compressed + 39) `div` 40 + 1 + dropped && Connection.inFlight settled == 0)
        application dictionary 14 requests settled
    forM_ [0,15] $ \probeSequence -> do
        seed <- right (Wire.sequenceNumber probeSequence)
        forM_ [0..15] $ \peerSequence -> forM_ [NoLoss,LoseProbe,LoseReply] $ \loss -> do
            discovering <- right (Connection.discover capacity seed baud timing (host 0) (host 5)) :: IO Session
            (synchronized,expected,at) <- discover loss False (host 0) peerSequence discovering
            (identified,requests) <- exchange compressed expected 1 0 at synchronized
            check "unknown-sequence startup reaches the complete dictionary" (Connection.dictionary identified == Just dictionary)
            application dictionary expected requests identified
    putStrLn "identify: 96 unknown-sequence startups through discovery, dictionary acquisition, configuration status and application replay passed"

collect :: Int -> B.ByteString -> Either Identify.Problem Identify.Transfer
collect size = go 0 Identify.start
  where
    go offset state bytes
        | B.null bytes = Identify.receive (Codec.Response offset B.empty) state
        | otherwise = let (chunk,rest) = B.splitAt size bytes
                      in Identify.receive (Codec.Response offset chunk) state
                          >>= \next -> go (offset + fromIntegral (B.length chunk)) next rest

host :: Rational -> Clock.Instant Clock.Host
host = Clock.hostTime . seconds

emitted :: Either (Connection.Problem Connection) (Link.Decision Connection) -> IO (Link.Output Connection)
emitted result = right result >>= \case
    Link.Emit output -> pure output
    other -> fail ("expected identify output: " ++ show other)

complete :: Session -> Link.Output Connection -> IO Session
complete session output = do
    let (result,next) = Connection.run session (Connection.complete (Link.finishes output) (Link.identifier output) Link.Written)
    _ <- right result
    pure next

-- The fixture supplies peer behavior and driver callbacks. All host-side
-- identification, acknowledgement and retry composition lives in Connection.
exchange :: B.ByteString -> Int -> Int -> Int -> Clock.Instant Clock.Host -> Session -> IO (Session,Int)
exchange compressed initialSequence dropped count now session = case Connection.dictionary session of
    Just _ -> pure (session,count)
    Nothing -> do
        check "identify fixture makes bounded progress" (count < (B.length compressed + 39) `div` 40 + 1 + dropped)
        let (sent,writing) = Connection.run session (Connection.service now Replay.Contiguous)
        original <- emitted sent
        completed <- complete writing original
        (ready,output) <- if count == 0 then case Connection.nextWake completed of
            Just wake -> do
                -- Lose the first request frame; the link still owns its replay.
                let (retried,replaying) = Connection.run completed (Connection.service wake Replay.Contiguous)
                replayed <- emitted retried
                finished <- complete replaying replayed
                check "frame replay retains the single outstanding request" (Connection.inFlight finished == 1)
                pure (finished,replayed)
            _ -> fail "lost request has no link retry obligation"
          else pure (completed,original)
        -- A replay may prepend a synchronization byte. Feed the peer's stream
        -- decoder instead of treating a whole transport write as one frame.
        let (events,_) = Stream.feed (Link.bytes output) Stream.empty
        frame <- case [value | Stream.Received _ value <- events] of
            [value] -> pure value
            _ -> fail "expected one identify request frame"
        check "fresh requests advance the peer's expected sequence across wrap"
            (fromIntegral (Wire.sequenceValue (Wire.frameSequence frame)) == (initialSequence + count) `mod` 16)
        (decoded,rest) <- right (Codec.decodeRequest (Wire.payloadBytes (Wire.framePayload frame)))
        let expectedOffset = min (B.length compressed) (40 * (count - min dropped (max 0 (count-1))))
        check "peer decodes the expected next offset"
            (decoded == Codec.Request (fromIntegral expectedOffset) 40 && B.null rest)
        let Codec.Request offset requested = decoded
            reply = Codec.Response offset (B.take (fromIntegral requested) (B.drop (fromIntegral offset) compressed))
            sequence' = Wire.nextSequence (Wire.frameSequence frame)
            at = Clock.after (seconds (1/1000)) (Link.finishes output)
        let loseResponse = count > 0 && count <= dropped
        encoded <- right (Codec.encodeResponse reply)
        let terminal = fromIntegral offset >= B.length compressed
            responseBytes | loseResponse = B.empty
                          | terminal = encoded <> "tail"
                          | otherwise = encoded
        responseBody <- right (Wire.payload responseBytes)
        let responseFrame = Wire.encodeFrame (Wire.frame sequence' responseBody)
            (headResult,partial) = Connection.run ready (Connection.receive at (B.take 2 responseFrame))
        if terminal then do
            let (beforeResult,before) = Connection.run ready (Connection.receive (host (4999/1000)) responseFrame)
            beforeNotices <- right beforeResult
            check "complete dictionary is admitted strictly before startup deadline"
                (length [() | Connection.Identified _ <- beforeNotices] == 1
                    && Connection.failure before == Nothing)
            forM_ [5,6] $ \late -> do
                let (lateResult,expired) = Connection.run ready (Connection.receive (host late) responseFrame)
                lateNotices <- right lateResult
                check "complete dictionary at or after deadline cannot revive startup"
                    (Connection.dictionary expired == Nothing
                        && Connection.failure expired == Just (Connection.StartupExpired (host 5))
                        && Connection.IdentificationFailed (Connection.StartupExpired (host 5)) `elem` lateNotices
                        && Connection.Unparsed responseBytes `elem` lateNotices)
          else pure ()
        headNotices <- right headResult
        check "split response frame does not publish a partial response" (null headNotices)
        let (received,acknowledged) = Connection.run partial (Connection.receive at (B.drop 2 responseFrame))
        notices <- right received
        check "dictionary handoff is emitted once and preserves the trailing payload"
            (if terminal then length [() | Connection.Identified _ <- notices] == 1
                && Connection.Unparsed "tail" `elem` notices
             else null [() | Connection.Identified _ <- notices])
        if loseResponse then do
            let (early,_) = Connection.run acknowledged (Connection.service at Replay.Contiguous)
            check "ACK without response releases link credit without an immediate application retry"
                (Connection.inFlight acknowledged == 0 && early == Right Link.NoOutput)
            wake <- maybe (fail "ACK-only response has no application wake") pure (Connection.nextWake acknowledged)
            exchange compressed initialSequence dropped (count+1) wake acknowledged
          else exchange compressed initialSequence dropped (count+1) at acknowledged

application :: Dictionary.Dictionary -> Int -> Int -> Session -> IO ()
application dictionary initialSequence requests session = do
    inspected <- inspectConfiguration dictionary initialSequence requests session
    tags <- right (Dictionary.stepperTags dictionary)
    let command = Command.ResetClock (Clock.wireTick 12000000) :: Command.Command Motor Device
        oid = Command.objectId 3
    body <- right (Wire.payload (Command.encode Wire.NativeBits tags oid command))
    let (sent,writing) = Connection.run inspected (Connection.send (host 101) body [] "configured-command")
    output <- emitted sent
    (frame,suffix) <- right (Wire.decodeFrame (Link.bytes output))
    check "one application frame in the driver write" (B.null suffix)
    check "application traffic continues the identification sequence"
        (fromIntegral (Wire.sequenceValue (Wire.frameSequence frame)) == (initialSequence+requests+1) `mod` 16)
    (decoded,rest) <- right (Command.decode tags oid (Wire.payloadBytes (Wire.framePayload frame)))
    check "discovered command schema reaches the same connection" (decoded == command && B.null rest)
    completed <- complete writing output
    wake <- maybe (fail "application frame has no retry wake") pure (Connection.nextWake completed)
    let (retried,replaying) = Connection.run completed (Connection.service wake Replay.Contiguous)
    replayed <- emitted retried
    let (events,_) = Stream.feed (Link.bytes replayed) Stream.empty
    check "peer receives the same application frame after loss"
        ([value | Stream.Received _ value <- events] == [frame])
    ready <- complete replaying replayed
    empty <- right (Wire.payload B.empty)
    let ack = Wire.encodeFrame (Wire.frame (Wire.nextSequence (Wire.frameSequence frame)) empty)
        (accepted,settled) = Connection.run ready (Connection.receive (Link.finishes replayed) ack)
    notices <- right accepted
    check "application metadata survives replay and acknowledgement"
        ([value | Connection.LinkNotice (Link.Accepted _ value) <- notices] == ["configured-command"]
            && Connection.inFlight settled == 0 && Connection.dictionary settled == Just dictionary)

inspectConfiguration :: Dictionary.Dictionary -> Int -> Int -> Session -> IO Session
inspectConfiguration dictionary initialSequence requests session = do
    tags <- right (Configuration.resolve dictionary)
    body <- right (Wire.payload (Configuration.encodeCommand tags Configuration.GetConfig))
    let (sent,writing) = Connection.run session (Connection.send (host 100) body [] "config-query")
    output <- emitted sent
    (frame,rest) <- right (Wire.decodeFrame (Link.bytes output))
    check "configuration query uses its discovered schema on the existing sequence"
        (Wire.payloadBytes (Wire.framePayload frame) == B.singleton 2 && B.null rest
            && fromIntegral (Wire.sequenceValue (Wire.frameSequence frame)) == (initialSequence+requests) `mod` 16)
    completed <- complete writing output
    -- Independent synthetic peer encoding: tag 5, ready, stored identity,
    -- not shutdown, 64 move slots. This observes state; it does not configure it.
    let statusBytes = B.singleton 5 <> B.concat (map (Wire.encodeWord32 Wire.NativeBits) [1,0x12345678,0,64])
    responseBody <- right (Wire.payload statusBytes)
    let reply = Wire.encodeFrame (Wire.frame (Wire.nextSequence (Wire.frameSequence frame)) responseBody)
        at = Clock.after (seconds (1/1000)) (Link.finishes output)
        (received,inspected) = Connection.run completed (Connection.receive at reply)
    notices <- right received
    check "query acknowledgement keeps application identity"
        ([value | Connection.LinkNotice (Link.Accepted _ value) <- notices] == ["config-query"])
    response <- case [bytes | Connection.Unparsed bytes <- notices] of
        [bytes] -> pure bytes
        _ -> fail "expected exactly one configuration response"
    (status,suffix) <- right (Configuration.decodeStatus tags response)
    check "firmware status reaches the host with exact identity and capacity"
        (status == Configuration.Status True (Configuration.identity 0x12345678) False 64
            && B.null suffix && Connection.inFlight inspected == 0)
    pure inspected

data ProbeLoss = NoLoss | LoseProbe | LoseReply deriving (Eq,Show)

-- Independent peer rule from command_find_block: a matching empty frame
-- advances the expected sequence; a mismatch does not. Both report the result.
discover :: ProbeLoss -> Bool -> Clock.Instant Clock.Host -> Int -> Session
    -> IO (Session,Int,Clock.Instant Clock.Host)
discover loss repeated now expected session = do
    let (sent,writing) = Connection.run session (Connection.service now Replay.Contiguous)
    output <- emitted sent
    let (events,_) = Stream.feed (Link.bytes output) Stream.empty
    frame <- case [value | Stream.Received _ value <- events] of
        [value] -> pure value
        _ -> fail "expected one discovery probe"
    check "sequence probe contains no firmware commands" (B.null (Wire.payloadBytes (Wire.framePayload frame)))
    let delivered = repeated || loss /= LoseProbe
        next = if delivered && fromIntegral (Wire.sequenceValue (Wire.frameSequence frame)) == expected
            then (expected+1) `mod` 16 else expected
    if not repeated && loss /= NoLoss then do
        completed <- complete writing output
        wake <- maybe (fail "lost discovery probe has no wake") pure (Connection.nextWake completed)
        discover loss True wake next completed
      else do
        sequence' <- right (Wire.sequenceNumber (fromIntegral next))
        suffixBody <- right (Wire.payload (Wire.encodeInt32 Wire.NativeBits 77 <> "probe-tail"))
        let ack = Wire.encodeFrame (Wire.frame sequence' Wire.emptyPayload)
            suffix = Wire.encodeFrame (Wire.frame sequence' suffixBody)
            at = Clock.after (seconds (1/1000)) (Link.finishes output)
            (partialResult,partial) = Connection.run writing (Connection.receive at (B.take 2 ack))
        partialNotices <- right partialResult
        check "partial discovery frame cannot establish sequence" (null partialNotices)
        let (received,synchronized) = Connection.run partial
                (Connection.receive at (B.drop 2 ack <> B.take 2 suffix))
        notices <- right received
        check "discovery reports precisely the peer's resulting sequence"
            ([s | Connection.LinkNotice (Link.SequenceEstablished s) <- notices] == [sequence']
                && Connection.inFlight synchronized == 0)
        let (blocked,_) = Connection.run synchronized (Connection.service at Replay.Contiguous)
        check "discovery response does not settle the outstanding probe write" (blocked == Right Link.AwaitCompletion)
        let (completion,ready) = Connection.run synchronized (Connection.complete at (Link.identifier output) Link.Written)
        _ <- right completion
        let (tailResult,retained) = Connection.run ready (Connection.receive at (B.drop 2 suffix))
        tailNotices <- right tailResult
        check "partial following frame survives sequence discovery"
            (Connection.Unparsed (Wire.payloadBytes suffixBody) `elem` tailNotices)
        pure (retained,next,at)
