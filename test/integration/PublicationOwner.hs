-- Author: Carter Schonwald
module PublicationOwner (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

-- The supplied connection has one-frame / 63-byte credit. Its peer is simulated here;
-- the separate pipe test exercises the same owner through real I/O.
run :: C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run now connection metadata = do
    body <- right (W.payload (B.singleton 14))
    let queue = foldl' (\q _ -> Outbox.enqueue body [] metadata q) Outbox.empty [1..3 :: Int]
    owner <- right (Publish.begin Publish.Accepted now queue connection)
    let (first,writing) = Publish.run owner (Publish.service now Replay.Contiguous)
    output <- right first >>= \case Link.Emit value -> pure value; other -> fail (show other)
    check "publication transfers only the emitted head"
        (length (Outbox.pending (Publish.unissued writing)) == 2 && Publish.inFlight writing == 1)
    let (callback,submitted) = Publish.run writing (Publish.complete now (Link.identifier output) Link.Submitted)
    _ <- right callback
    let later = C.after (seconds (1/100)) now
        (waiting,full) = Publish.run submitted (Publish.service later Replay.Contiguous)
    check "full frame credit is backpressure and retains the unissued suffix"
        (waiting == Right Link.NoOutput && Publish.failure full == Nothing
            && length (Outbox.pending (Publish.unissued full)) == 2 && Publish.result full == Nothing)
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    let ack = W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) W.emptyPayload)
        (received,accepted) = Publish.run full (Publish.receive later ack)
    _ <- right received
    let (second,next) = Publish.run accepted (Publish.service later Replay.Contiguous)
    nextOutput <- right second >>= \case Link.Emit value -> pure value; other -> fail (show other)
    check "acknowledgement permits the next original command on the same link"
        (length (Outbox.pending (Publish.unissued next)) == 1 && Publish.inFlight next == 1)
    let (failedWrite,failed) = Publish.run next (Publish.complete later (Link.identifier nextOutput) Link.Failed)
    _ <- right failedWrite
    check "write failure preserves issued work and unissued suffix separately"
        (Publish.failure failed == Just Publish.WriteFailed && Publish.inFlight failed == 1
            && length (Outbox.pending (Publish.unissued failed)) == 1
            && case Publish.release failed of Nothing -> True; _ -> False)
    empty <- right (Publish.begin Publish.Accepted now Outbox.empty connection)
    check "empty settled batch releases its original connection" (Publish.result empty == Just ())
    large <- right (W.payload (B.replicate 55 14))
    delayed <- right (Publish.begin Publish.Accepted now
        (Outbox.enqueue large [] metadata (Outbox.enqueue body [] metadata Outbox.empty)) connection)
    let (sent,writingSmall) = Publish.run delayed (Publish.service now Replay.Contiguous)
    smallOutput <- right sent >>= \case Link.Emit value -> pure value; other -> fail (show other)
    let (submittedSmall,small) = Publish.run writingSmall
            (Publish.complete now (Link.identifier smallOutput) Link.Submitted)
    _ <- right submittedSmall
    (smallFrame,_) <- right (W.decodeFrame (Link.bytes smallOutput))
    let frontier = W.nextSequence (W.frameSequence smallFrame)
        response = W.encodeFrame (W.frame frontier body)
        (dataReceived,dataAccepted) = Publish.run small (Publish.receive later response)
    _ <- right dataReceived
    let (blocked,retained) = Publish.run dataAccepted (Publish.service later Replay.Contiguous)
    check "accepted data can retain bytes: wait even with zero frames in flight"
        (Publish.inFlight retained == 0 && blocked == Right Link.NoOutput
            && Publish.failure retained == Nothing && length (Outbox.pending (Publish.unissued retained)) == 1)
    let (notified,freed) = Publish.run retained
            (Publish.receive later (W.encodeFrame (W.frame frontier W.emptyPayload)))
    _ <- right notified
    let (resumed,largeIssued) = Publish.run freed (Publish.service later Replay.Contiguous)
    check "notification releases byte credit and resumes the retained head"
        (case resumed of Right (Link.Emit _) -> null (Outbox.pending (Publish.unissued largeIssued)); _ -> False)
    oversized <- right (W.payload (B.replicate 59 14))
    impossible <- right (Publish.begin Publish.Accepted now (Outbox.enqueue oversized [] metadata Outbox.empty) connection)
    let (rejected,preserved) = Publish.run impossible (Publish.service now Replay.Contiguous)
    check "a frame larger than the entire budget fails without losing the head"
        (case rejected of
            Left (Publish.Transport (Connection.Transport (Link.Credit _))) ->
                Publish.inFlight preserved == 0 && length (Outbox.pending (Publish.unissued preserved)) == 1
                    && Publish.failure preserved /= Nothing
            _ -> False)
    crowded <- right (Publish.begin Publish.Accepted now
        (Outbox.enqueue oversized [] metadata (Outbox.enqueue body [] metadata Outbox.empty)) connection)
    let (crowdedSend,crowdedWriting) = Publish.run crowded (Publish.service now Replay.Contiguous)
    crowdedOutput <- right crowdedSend >>= \case Link.Emit value -> pure value; other -> fail (show other)
    let (crowdedCallback,crowdedSubmitted) = Publish.run crowdedWriting
            (Publish.complete now (Link.identifier crowdedOutput) Link.Submitted)
    _ <- right crowdedCallback
    let (crowdedRejected,crowdedFailed) = Publish.run crowdedSubmitted (Publish.service later Replay.Contiguous)
    check "temporary frame pressure cannot hide a permanently oversized head"
        (case crowdedRejected of
            Left (Publish.Transport (Connection.Transport (Link.Credit _))) ->
                Publish.inFlight crowdedFailed == 1 && length (Outbox.pending (Publish.unissued crowdedFailed)) == 1
            _ -> False)
    single <- right (Publish.begin Publish.Accepted now (Outbox.enqueue body [] metadata Outbox.empty) connection)
    let (singleSend,singleWriting) = Publish.run single (Publish.service now Replay.Contiguous)
    singleOutput <- right singleSend >>= \case Link.Emit value -> pure value; other -> fail (show other)
    (singleFrame,_) <- right (W.decodeFrame (Link.bytes singleOutput))
    let (earlyAck,stillWriting) = Publish.run singleWriting (Publish.receive later
            (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence singleFrame)) W.emptyPayload)))
    _ <- right earlyAck
    check "acceptance does not release an outstanding write callback"
        (Publish.inFlight stillWriting == 0 && Publish.result stillWriting == Nothing)
    shutdown <- right (W.payload (B.pack [19,7]))
    let (shutdownInput,shutdownState) = Publish.run stillWriting (Publish.receive later
            (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence singleFrame)) shutdown)))
    _ <- right shutdownInput
    let (shutdownCallback,shutdownDone) = Publish.run shutdownState
            (Publish.complete later (Link.identifier singleOutput) Link.Submitted)
    _ <- right shutdownCallback
    check "shutdown prevents final publication success after callback settlement"
        (Publish.result shutdownDone == Nothing && Publish.nextWake shutdownDone == Nothing
            && case Publish.release shutdownDone of Nothing -> True; _ -> False)
    let (blockedByShutdown,_) = Publish.run shutdownDone (Publish.service later Replay.Contiguous)
    check "publication service exposes the connection failure"
        (case blockedByShutdown of Left (Publish.Transport (Connection.Unavailable (Connection.DeviceShutdown _))) -> True; _ -> False)
    let (lateCallback,settled) = Publish.run stillWriting
            (Publish.complete later (Link.identifier singleOutput) Link.Submitted)
    _ <- right lateCallback
    check "the final callback releases an already accepted batch" (Publish.result settled == Just ())
    processed <- right (Publish.begin Publish.Processed now (Outbox.enqueue body [] metadata Outbox.empty) connection)
    let (processedSend,processedWriting) = Publish.run processed (Publish.service now Replay.Contiguous)
    processedOutput <- right processedSend >>= \case Link.Emit value -> pure value; other -> fail (show other)
    (processedFrame,_) <- right (W.decodeFrame (Link.bytes processedOutput))
    let processedFrontier = W.nextSequence (W.frameSequence processedFrame)
        (processedCallback,processedSubmitted) = Publish.run processedWriting
            (Publish.complete later (Link.identifier processedOutput) Link.Submitted)
    _ <- right processedCallback
    let (dataAck,dispatching) = Publish.run processedSubmitted
            (Publish.receive later (W.encodeFrame (W.frame processedFrontier body)))
    _ <- right dataAck
    check "processed publication waits past data acceptance of the final frame"
        (Publish.inFlight dispatching == 0 && Publish.result dispatching == Nothing)
    let (dispatchAck,dispatched) = Publish.run dispatching
            (Publish.receive later (W.encodeFrame (W.frame processedFrontier W.emptyPayload)))
    _ <- right dispatchAck
    check "empty ACK establishes dispatch completion without claiming pulse completion"
        (Publish.result dispatched == Just ())
