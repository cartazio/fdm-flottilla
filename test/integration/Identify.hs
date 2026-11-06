{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Identify (run) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Monad (forM_, foldM, unless)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Either (isLeft)
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Identify qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as Clock
import Fleetholm.Mechanics
import Fleetholm.Runtime.Identify qualified as Identify
import Fleetholm.Runtime.Identify.Exchange qualified as Exchange
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Stream qualified as Stream
import Fleetholm.Runtime.Transmission qualified as Transmission
import IdentifyExchange qualified

data Connection
data Device
type Session = Link.Session Connection Device Exchange.Attempt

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
    let session = Link.start capacity initialSequence baud timing (host 0) :: Session
    forM_ [1,5] $ \dropped -> do
        (collected,settled,requests) <- exchange compressed dropped 0 (host 0) session Exchange.start
        check "identify response stream hands off the exact dictionary" (Exchange.result collected == Just dictionary)
        check "completed exchange has no request or wake"
            (Exchange.request (host 100) collected == Right Nothing && Exchange.nextWake collected == Nothing)
        check "transfer crosses a sequence wrap and settles frame ownership"
            (requests == (B.length compressed + 39) `div` 40 + 1 + dropped && null (Link.pending settled))
        check "terminal collector rejects further data" (isLeft (Exchange.receive (Codec.Response 0 "late") collected))
    putStrLn "identify: bootstrap codecs and collection through link replay, runtime response retries, sequence wrap and dictionary resolution passed"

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

emitted :: Either (Link.Problem Connection) (Link.Decision Connection) -> IO (Link.Output Connection)
emitted result = right result >>= \case
    Link.Emit output -> pure output
    other -> fail ("expected identify output: " ++ show other)

complete :: Session -> Link.Output Connection -> IO Session
complete session output = do
    let (result,next) = Link.run session (Link.complete (Link.finishes output) (Link.identifier output) Link.Written)
    _ <- right result
    pure next

-- Established transport fixture. Link owns frame replay, Exchange owns fresh
-- requests after ACK-only responses. The fixture merely services their wakes.
exchange :: B.ByteString -> Int -> Int -> Clock.Instant Clock.Host -> Session -> Exchange.Exchange
    -> IO (Exchange.Exchange,Session,Int)
exchange compressed dropped count now session transfer = do
  offered <- right (Exchange.request now transfer)
  case offered of
    Nothing -> pure (transfer,session,count)
    Just (token,request) -> do
        check "identify fixture makes bounded progress" (count < (B.length compressed + 39) `div` 40 + 1 + dropped)
        body <- right (Wire.payload (Codec.encodeRequest request))
        let (sent,writing) = Link.run session (Link.send now body [] token)
        original <- emitted sent
        submitted <- right (Exchange.submitted now token transfer)
        completed <- complete writing original
        (ready,output) <- if count == 0 then case Link.nextWake completed of
            Just (Link.RetryWake wake _) -> do
                -- Lose the first request frame; the link still owns its replay.
                let (retried,replaying) = Link.run completed (Link.service wake Replay.Contiguous)
                replayed <- emitted retried
                finished <- complete replaying replayed
                check "frame replay cannot issue an application retry"
                    (Exchange.request wake submitted == Right Nothing && Exchange.nextWake submitted == Nothing)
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
            (fromIntegral (Wire.sequenceValue (Wire.frameSequence frame)) == (14 + count) `mod` 16)
        (decoded,rest) <- right (Codec.decodeRequest (Wire.payloadBytes (Wire.framePayload frame)))
        check "peer decodes the emitted request" (decoded == request && B.null rest)
        let Codec.Request offset requested = decoded
            reply = Codec.Response offset (B.take (fromIntegral requested) (B.drop (fromIntegral offset) compressed))
            sequence' = Wire.nextSequence (Wire.frameSequence frame)
            at = Clock.after (seconds (1/1000)) (Link.finishes output)
        let loseResponse = count > 0 && count <= dropped
        responseBytes <- if loseResponse then pure B.empty else right (Codec.encodeResponse reply)
        responseBody <- right (Wire.payload responseBytes)
        let responseFrame = Wire.encodeFrame (Wire.frame sequence' responseBody)
            (headResult,partial) = Link.run ready (Link.receive at (B.take 2 responseFrame))
        headNotices <- right headResult
        check "split response frame does not publish a partial response" (null headNotices)
        let (received,acknowledged) = Link.run partial (Link.receive at (B.drop 2 responseFrame))
        notices <- right received
        let accepted = foldl (\state acceptedToken -> Exchange.acknowledge at acceptedToken state)
                submitted [acceptedToken | Link.Accepted _ acceptedToken <- notices]
        -- Observe the whole receive batch before asking for another request:
        -- even the final attempt may carry both its ACK and useful response.
        next <- foldM accept accepted [payload | Link.Response payload <- notices]
        if loseResponse then do
            check "ACK without response releases link credit without an immediate application retry"
                (null (Link.pending acknowledged) && Exchange.request at next == Right Nothing)
            wake <- maybe (fail "ACK-only response has no application wake") pure (Exchange.nextWake next)
            exchange compressed dropped (count+1) wake acknowledged next
          else exchange compressed dropped (count+1) at acknowledged next
  where
    accept state payload = do
        (response,rest) <- right (Codec.decodeResponse (Wire.payloadBytes payload))
        check "one complete identify response in fixture payload" (B.null rest)
        right (Exchange.receive response state)
