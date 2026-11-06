{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Connection (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.Identify qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as K
import Fleetholm.Runtime.Identify.Exchange qualified as E
import Fleetholm.Runtime.Link qualified as L
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RT
import Fleetholm.Runtime.Transmission qualified as X

data Connection
data Device
type Session = K.Session Connection Device String

check :: String -> Bool -> IO ()
check label value = unless value (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

run :: IO ()
run = do
    limits <- right (R.limits 1 128)
    sequence0 <- right (W.sequenceNumber 0)
    baud <- right (X.bitRate 250000)
    timing <- right (RT.config RT.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    body <- right (W.payload "command")
    initial <- right (K.start limits sequence0 baud timing (host 0) (host 5)) :: IO Session
    discovering <- right (K.discover limits sequence0 baud timing (host 0) (host 5)) :: IO Session
    undiscovered <- silence 0 (host 0) discovering
    check "sequence discovery shares the connection startup deadline"
        (K.failure undiscovered == Just (K.StartupExpired (host 5)) && K.inFlight undiscovered == 0)
    let raw = L.discover limits sequence0 baud timing (host 0) :: L.Session Connection Device String
        (premature,_) = L.run raw (L.send (host 0) body [] "premature")
    check "an unknown sequence cannot issue application frames" (premature == Left L.SequenceUnknown)
    let (corruption,stillSeeking) = L.run raw (L.receive (host 0) (B.pack [0,126]))
    _ <- right corruption
    check "framing corruption cannot establish the peer sequence" (not (L.sequenceKnown stillSeeking))
    check "startup deadline must follow connection creation"
        (K.start limits sequence0 baud timing (host 0) (host 0) == (Left (K.DeadlineNotAfterStart (host 0) (host 0)) :: Either K.StartProblem Session))
    let (early,untouched) = K.run initial (K.send (host 0) body [] "early")
    check "application publication requires identification" (early == Left K.NotIdentified && untouched == initial)
    let (sent,writing) = K.run initial (K.service (host 0) Replay.Contiguous)
    output <- right sent >>= \case L.Emit o -> pure o; other -> fail (show other)
    check "only the startup deadline remains during an outstanding write" (K.nextWake writing == Just (host 5))
    let (busy,stillWriting) = K.run writing (K.service (host 0) Replay.Contiguous)
    check "outstanding driver callback prevents duplicate publication"
        (busy == Right L.AwaitCompletion && stillWriting == writing)
    ackBody <- right (W.payload B.empty)
    let ack = W.encodeFrame (W.frame (W.nextSequence sequence0) ackBody)
        (received,ackedWriting) = K.run writing (K.receive (L.finishes output) ack)
    _ <- right received
    check "ACK before write completion does not enable a retry wake" (K.nextWake ackedWriting == Just (host 5))
    let (completed,acked) = K.run ackedWriting (K.complete (L.finishes output) (L.identifier output) L.Written)
    _ <- right completed
    check "write completion exposes application deadline" (K.nextWake acked == Just (C.after (seconds (1/100)) (L.finishes output)))
    let (written,waiting) = K.run writing (K.complete (L.finishes output) (L.identifier output) L.Written)
    _ <- right written
    progressBytes <- right (Codec.encodeResponse (Codec.Response 0 "partial"))
    progressBody <- right (W.payload progressBytes)
    let progressFrame = W.encodeFrame (W.frame sequence0 progressBody)
        (progressResult,progressed) = K.run waiting (K.receive (L.finishes output) progressFrame)
    _ <- right progressResult
    let (held,heldState) = K.run progressed (K.service (L.finishes output) Replay.Contiguous)
    check "response progress cannot steal outstanding link credit"
        (held == Right L.NoOutput && K.inFlight heldState == 1)
    let (lateAck,credited) = K.run progressed (K.receive (L.finishes output) ack)
    _ <- right lateAck
    let (nextRequest,nextWriting) = K.run credited (K.service (L.finishes output) Replay.Contiguous)
    nextOutput <- right nextRequest >>= \case L.Emit o -> pure o; other -> fail (show other)
    (nextFrame,_) <- right (W.decodeFrame (L.bytes nextOutput))
    (nextBody,_) <- right (Codec.decodeRequest (W.payloadBytes (W.framePayload nextFrame)))
    check "late ACK releases credit for the progressed offset"
        (nextBody == Codec.Request 7 40 && K.inFlight nextWriting == 1)
    unknownBody <- right (W.payload (W.encodeInt32 W.NativeBits 77 <> "opaque"))
    let unknown = W.encodeFrame (W.frame (W.nextSequence sequence0) unknownBody)
        (unknownResult,unknownState) = K.run waiting (K.receive (L.finishes output) unknown)
    unknownNotices <- right unknownResult
    check "unknown bootstrap payload is preserved without guessing its schema"
        (K.Unparsed (W.payloadBytes unknownBody) `elem` unknownNotices && K.failure unknownState == Nothing)
    malformed <- right (W.payload (B.pack [0,0]))
    let malformedFrame = W.encodeFrame (W.frame (W.nextSequence sequence0) malformed)
        (badResult,failed) = K.run waiting (K.receive (L.finishes output) malformedFrame)
    badNotices <- right badResult
    check "malformed identification is reported and latched"
        (K.IdentificationFailed (K.Malformed Codec.MissingLength) `elem` badNotices
            && K.failure failed == Just (K.Malformed Codec.MissingLength))
    let (stopped,_) = K.run failed (K.service (host 1) Replay.Contiguous)
    check "failed identification cannot publish further work"
        (stopped == Left (K.Identification (K.Malformed Codec.MissingLength)) && K.nextWake failed == Nothing)
    let (badWhileWriting,failedWriting) = K.run writing (K.receive (L.finishes output) malformedFrame)
    _ <- right badWhileWriting
    let (settledFailure,failedComplete) = K.run failedWriting
            (K.complete (L.finishes output) (L.identifier output) L.Written)
    check "identification failure still permits the outstanding driver callback"
        (settledFailure == Right () && K.failure failedComplete == K.failure failedWriting)
    exhausted <- exhaust 0 (host 0) initial
    check "response retry exhaustion is latched by the connection owner"
        (K.failure exhausted == Just (K.Exchange E.ResponseTimeout) && K.nextWake exhausted == Nothing)
    silent <- silence 0 (host 0) initial
    check "unacknowledged transport replay is bounded by startup deadline"
        (K.failure silent == Just (K.StartupExpired (host 5)) && K.inFlight silent == 1 && K.nextWake silent == Nothing)
    let (expired,expiredWriting) = K.run writing (K.service (host 5) Replay.Contiguous)
    check "startup expiry does not wait for a stalled driver callback"
        (expired == Left (K.Identification (K.StartupExpired (host 5))) && K.nextWake expiredWriting == Nothing)
    let (lateCompletion,expiredSettled) = K.run expiredWriting (K.complete (host 6) (L.identifier output) L.Written)
    check "late driver callback settles without resurrecting expired startup"
        (lateCompletion == Right () && K.failure expiredSettled == Just (K.StartupExpired (host 5)))
    let (regressed,afterRegression) = K.run expiredWriting (K.receive (host 4) ack)
    check "deadline observation retains monotone host time"
        (regressed == Left (K.Transport (L.ClockRegressed (host 5) (host 4))) && afterRegression == expiredWriting)
    let (expiryInput,expiredInput) = K.run waiting (K.receive (host 5) progressFrame)
    expiryNotices <- right expiryInput
    check "late response input reports expiry and preserves its uninterpreted bytes"
        (K.IdentificationFailed (K.StartupExpired (host 5)) `elem` expiryNotices
            && K.Unparsed progressBytes `elem` expiryNotices && K.dictionary expiredInput == Nothing)
    let (again,_) = K.run expiredInput (K.receive (host 6) progressFrame)
    repeated <- right again
    check "latched expiry is announced only once"
        (null [() | K.IdentificationFailed _ <- repeated])
    let (completionAtExpiry,completionExpired) = K.run writing (K.complete (host 5) (L.identifier output) L.Written)
    check "completion itself observes startup expiry"
        (completionAtExpiry == Right () && K.failure completionExpired == Just (K.StartupExpired (host 5)))
    putStrLn "connection: publication gate, delayed credit, write ownership, opaque input, failure and startup deadlines passed"

silence :: Int -> C.Instant C.Host -> Session -> IO Session
silence attempts now state = do
    check "silent peer fixture terminates" (attempts < 20)
    let (result,next) = K.run state (K.service now Replay.Contiguous)
    case result of
        Left (K.Identification (K.StartupExpired deadline)) -> do
            check "silent peer stops at the declared deadline" (now == deadline && deadline == host 5)
            pure next
        Right (L.Emit output) -> do
            let (completed,waiting) = K.run next (K.complete (L.finishes output) (L.identifier output) L.Written)
            _ <- right completed
            wake <- maybe (fail "silent peer has neither retry nor startup deadline") pure (K.nextWake waiting)
            silence (attempts+1) wake waiting
        other -> fail ("unexpected silent-peer decision: " ++ show other)

exhaust :: Int -> C.Instant C.Host -> Session -> IO Session
exhaust attempt now state = do
    let (sent,writing) = K.run state (K.service now Replay.Contiguous)
    output <- right sent >>= \case L.Emit o -> pure o; other -> fail (show other)
    (frame,_) <- right (W.decodeFrame (L.bytes output))
    let at = L.finishes output
        (completed,waiting) = K.run writing (K.complete at (L.identifier output) L.Written)
    _ <- right completed
    empty <- right (W.payload B.empty)
    let ack = W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) empty)
        (received,acked) = K.run waiting (K.receive at ack)
    _ <- right received
    if attempt < 5 then do
        wake <- maybe (fail "missing application retry wake") pure (K.nextWake acked)
        exhaust (attempt+1) wake acked
      else do
        let (result,failed) = K.run acked (K.service at Replay.Contiguous)
        check "six unanswered attempts terminate without another write"
            (result == Left (K.Identification (K.Exchange E.ResponseTimeout)) && K.inFlight failed == 0)
        pure failed
