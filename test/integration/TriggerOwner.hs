{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module TriggerOwner (run) where

import Control.Monad (forM_,unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (seconds)
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Trigger qualified as Owner
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
wire :: [Word32] -> B.ByteString
wire = B.concat . map (W.encodeWord32 W.NativeBits)

run :: C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run now connection metadata = do
    samples <- right (E.sampling 180 4 12000 False)
    timing <- right (Owner.schedule (C.tick 1200000) 360000 1200000)
    let plan = Owner.Plan (T.group 2) (Owner.OnEndstop (E.input 1) samples) (Owner.motor (S.objectId 0) :| []) timing
        setupBy = C.after (seconds 1) now
        begin = Owner.begin plan metadata now setupBy (C.after (seconds 60) now) connection
    initial <- right begin
    watchdog <- right (Owner.begin plan {Owner.detection=Owner.NoEndstop}
        metadata now setupBy (C.after (seconds 60) now) connection)
    (wat1,b1) <- exchange [25,2,1200000,360000,4] [] (now,watchdog)
    (wat2,b2) <- exchange [28,0,2] [] (wat1,b1)
    (wat3,b3) <- exchange [26,2,2400000] [] (wat2,b2)
    let ((),requested) = Owner.run b3 (Owner.cancel T.pastEndTime)
    (_,watchdogDone) <- exchange [27,2,3] [[29,2,0,3,0]] (wat3,requested)
    check "watchdog-only motion arms a timeout and cleans up without touching an endstop"
        (case (Owner.result watchdogDone,Owner.release watchdogDone) of
            (Just report,Just _) -> T.triggerReason report == T.pastEndTime
            _ -> False)
    let (lateSetup,missedSetup) = Owner.run initial (Owner.service setupBy Replay.Contiguous)
    check "an unstarted setup expires independently of the activation deadline"
        (lateSetup == Left (Owner.Lifecycle (Owner.SetupExpired setupBy)) && Owner.result missedSetup == Nothing)
    check "setup deadline must be future and no later than the activation deadline"
        (isLeft (Owner.begin plan metadata now now (C.after (seconds 60) now) connection)
            && isLeft (Owner.begin plan metadata now (C.after (seconds 61) now) (C.after (seconds 60) now) connection))
    -- Requesting cancellation before anything is sent must still attach the
    -- motor before firing, and must not leave a switch timer newly armed.
    let ((),cancelled) = Owner.run initial (Owner.cancel T.hostRequest)
    (at1,s1) <- exchange [25,2,1200000,360000,4] [] (now,cancelled)
    (at2,s2) <- exchange [28,0,2] [] (at1,s1)
    (at3,s3) <- exchange [21,1,0,0,0,0,0,0,0] [] (at2,s2)
    (_,done) <- exchange [27,2,2] [[29,2,0,2,0]] (at3,s3)
    check "cancel-before-start still stops attached motors and settles cleanup"
        (case Owner.result done of Just report -> T.triggerReason report == T.hostRequest; _ -> False)
    check "only a completed lifecycle releases its connection"
        (case (Owner.release initial,Owner.release done) of (Nothing,Just _) -> True; _ -> False)
    -- An old report before the start fence cannot finish the new activation.
    (t1,a1) <- exchange [25,2,1200000,360000,4] [[29,2,0,1,0]] (now,initial)
    check "old inactive report is discarded at start" (Owner.result a1 == Nothing)
    (t2,a2) <- exchange [28,0,2] [] (t1,a1)
    -- Cancellation at the arming boundary withdraws unsent timers. A callback
    -- for an already-issued timeout still has to settle before cleanup.
    let ((),beforeArm) = Owner.run a2 (Owner.cancel T.hostRequest)
    (ba,bs) <- exchange [21,1,0,0,0,0,0,0,0] [] (t2,beforeArm)
    check "cancellation withdraws both unissued arming commands" (length (Outbox.pending (Owner.withdrawn bs)) == 2)
    _ <- exchange [27,2,2] [[29,2,0,2,0]] (ba,bs)
    (timeoutOutput,timeoutWriting) <- issue [26,2,2400000] (t2,a2)
    let ((),cancelWriting) = Owner.run timeoutWriting (Owner.cancel T.hostRequest)
    timeoutAck <- responseTo timeoutOutput []
    let timeoutReceivedAt = C.after (seconds (1/100)) t2
        (timeoutReceived,timeoutAnswered) = Owner.run cancelWriting (Owner.receive timeoutReceivedAt timeoutAck)
    _ <- right timeoutReceived
    check "withdrawal retains the issued timeout's outstanding callback"
        (Owner.result timeoutAnswered == Nothing && length (Outbox.pending (Owner.withdrawn timeoutAnswered)) == 1)
    let timeoutCompletedAt = C.after (seconds (2/100)) t2
        (timeoutCallback,timeoutSettled) = Owner.run timeoutAnswered
            (Owner.complete timeoutCompletedAt (Link.identifier timeoutOutput) Link.Submitted)
    _ <- right timeoutCallback
    (ca,cs) <- exchange [21,1,0,0,0,0,0,0,0] [] (C.after (seconds (3/100)) t2,timeoutSettled)
    _ <- exchange [27,2,2] [[29,2,0,2,0]] (ca,cs)
    (t3,a3) <- exchange [26,2,2400000] [] (t2,a2)
    (armingOutput,armingWriting) <- issue [21,1,1200000,180,4,12000,0,2,1] (t3,a3)
    armingAck <- responseTo armingOutput []
    let (armingReceived,armingAnswered) = Owner.run armingWriting
            (Owner.receive (C.after (seconds (-1/100)) setupBy) armingAck)
    _ <- right armingReceived
    let (armingLate,armingExpired) = Owner.run armingAnswered
            (Owner.complete setupBy (Link.identifier armingOutput) Link.Submitted)
    check "a processed arming command still needs its callback before setup expiry"
        (armingLate == Left (Owner.Lifecycle (Owner.SetupExpired setupBy)) && Owner.result armingExpired == Nothing)
    (t4,a4) <- exchange [21,1,1200000,180,4,12000,0,2,1] [[29,2,1,0,1560000]] (t3,a3)
    -- Renewal uses the report's device clock, never the host delivery time.
    (t5,a5) <- exchange [26,2,2760000] [[29,2,0,4,1600000]] (t4,a4)
    (t6,a6) <- exchange [21,1,0,0,0,0,0,0,0] [] (t5,a5)
    (_,finished) <- exchange [27,2,2] [[29,2,0,4,0]] (t6,a6)
    check "a watchdog stop retains its reason through explicit cleanup"
        (case Owner.result finished of Just report -> T.triggerReason report == T.commsTimeout; _ -> False)
    check "watchdog schedule rejects zero periods and periods that cannot renew before expiry"
        (all isLeft [Owner.schedule (C.tick 0) 0 100
                    ,Owner.schedule (C.tick 0) 100 100
                    ,Owner.schedule (C.tick 0) 1 2147483648])
    check "group, sensor and motor object identities must be disjoint"
        (case Owner.begin (plan {Owner.triggerGroup=T.group 0}) metadata now setupBy (C.after (seconds 60) now) connection of
            Left (Owner.DuplicateObjects [0]) -> True; _ -> False)
    fault (Owner.Lifecycle Owner.MissingStopReport) [27,2,2] [] (at3,s3)
    fault (Owner.Lifecycle (Owner.ConflictingReasons T.commsTimeout T.endstopHit))
        [27,2,2] [[29,2,0,1,0]] (t6,a6)
    fault (Owner.Lifecycle (Owner.InactiveBeforeArming T.endstopHit))
        [28,0,2] [[29,2,0,1,0]] (t1,a1)
    fault (Owner.Lifecycle (Owner.Malformed (T.InvalidFlag 2)))
        [26,2,2400000] [[29,2,2,0,0]] (t2,a2)
    -- Link processing and the local callback are separate. Even a valid stop
    -- report before the deadline cannot authorize a callback at the deadline.
    let expires = C.after (seconds 60) now
        lateIssue = C.after (seconds 59) now
    (output,writing) <- issue [27,2,2] (lateIssue,s3)
    response <- responseTo output [[29,2,0,2,0]]
    let (received,answered) = Owner.run writing (Owner.receive (C.after (seconds (1/100)) lateIssue) response)
    _ <- right received
    let (late,expired) = Owner.run answered (Owner.complete expires (Link.identifier output) Link.Submitted)
    check "deadline equality cannot produce successful cleanup"
        (late == Left (Owner.Lifecycle (Owner.Expired expires)) && Owner.result expired == Nothing)
    -- Shutdown in the same input batch as a stop report must win over success;
    -- the outstanding callback still belongs to the retained publication owner.
    (lastOutput,lastWriting) <- issue [27,2,2] (at3,s3)
    shutdown <- responseTo lastOutput [[29,2,0,2,0],[18,123,7]]
    let shutdownAt = C.after (seconds (1/100)) at3
        (shutdownReceived,shut) = Owner.run lastWriting (Owner.receive shutdownAt shutdown)
    _ <- right shutdownReceived
    let (callback,drained) = Owner.run shut (Owner.complete shutdownAt (Link.identifier lastOutput) Link.Submitted)
    _ <- right callback
    let (blocked,_) = Owner.run drained (Owner.service shutdownAt Replay.Contiguous)
    check "firmware shutdown prevents release after a stop report"
        (Owner.result drained == Nothing && case blocked of
            Left (Owner.Publication (Publish.Transport (Connection.Unavailable (Connection.DeviceShutdown _)))) -> True
            _ -> False)
    -- Timers are low words. A real rollover must advance renewal, while older
    -- or repeated reports must not postpone the watchdog from host wall time.
    let base = maxBound - 600000 :: Word32
        lease = 1200000
        newer = base + 360000
    wrapped <- right (Owner.schedule (C.tick (toInteger base)) 360000 lease)
    wrapping <- right (Owner.begin (plan {Owner.timing=wrapped}) metadata now setupBy expires connection)
    w1 <- exchange [25,2,base,360000,4] [] (now,wrapping)
    w2 <- exchange [28,0,2] [] w1
    w3 <- exchange [26,2,base+lease] [] w2
    w4 <- exchange [21,1,base,180,4,12000,0,2,1] [[29,2,1,0,newer]] w3
    (afterRenew,renewed) <- exchange [26,2,newer+lease] [[29,2,1,0,base+100],[29,3,0,1,0]] w4
    let (idle,_) = Owner.run renewed (Owner.service afterRenew Replay.Contiguous)
    check "wrapped renewal advances once; stale and unrelated reports add no work" (idle == Right Link.NoOutput)
    let (pastSetup,monitoring) = Owner.run renewed (Owner.service (C.after (seconds 2) now) Replay.Contiguous)
    check "a settled activation no longer carries the setup deadline"
        (pastSetup == Right Link.NoOutput && Owner.failure monitoring == Nothing && Owner.nextWake monitoring == Just expires)
    -- A scheduled request is an operation event, not the runner's failure
    -- deadline. It must wake an otherwise idle connection and run cleanup.
    let stopAt = C.after (seconds 3) now
        ((),scheduled) = Owner.run monitoring (Owner.cancelAt stopAt T.pastEndTime)
        (early,stillWaiting) = Owner.run scheduled
            (Owner.service (C.after (seconds (-1/100)) stopAt) Replay.Contiguous)
    check "scheduled cancellation wakes idle monitoring without stopping early"
        (early == Right Link.NoOutput && Owner.nextWake stillWaiting == Just stopAt)
    forM_ [T.pastEndTime,T.endstopHit] $ \actualReason -> do
        (cleanupAt,cleaning) <- exchange [21,1,0,0,0,0,0,0,0] [] (stopAt,stillWaiting)
        (_,stopped) <- exchange [27,2,3] [[29,2,0,fromIntegral (T.reasonCode actualReason),0]] (cleanupAt,cleaning)
        check "scheduled stop performs cleanup and preserves the MCU's winning reason"
            (case Owner.result stopped of Just report -> T.triggerReason report == actualReason; _ -> False)
    let ((),atExpiry) = Owner.run monitoring (Owner.cancelAt expires T.pastEndTime)
        (expiredRequest,_) = Owner.run atExpiry (Owner.service expires Replay.Contiguous)
    check "an activation deadline is failure, not a scheduled successful stop"
        (expiredRequest == Left (Owner.Lifecycle (Owner.Expired expires)))
    let ((),laterFirst) = Owner.run monitoring (Owner.cancelAt (C.after (seconds 4) now) T.hostRequest)
        ((),earlierLast) = Owner.run laterFirst (Owner.cancelAt stopAt T.pastEndTime)
        ((),sameTime) = Owner.run earlierLast (Owner.cancelAt stopAt T.hostRequest)
    (earlyCleanup,earlyCleaning) <- exchange [21,1,0,0,0,0,0,0,0] [] (stopAt,sameTime)
    _ <- exchange [27,2,3] [[29,2,0,3,0]] (earlyCleanup,earlyCleaning)
    let ((),manual) = Owner.run scheduled (Owner.cancel T.hostRequest)
    (manualAt,manualCleaning) <- exchange [21,1,0,0,0,0,0,0,0] [] (C.after (seconds (1/100)) (C.after (seconds 2) now),manual)
    _ <- exchange [27,2,2] [[29,2,0,2,0]] (manualAt,manualCleaning)
    pure ()
  where isLeft (Left _) = True; isLeft _ = False

-- Exercise real framing, ACK processing and callback ownership. Data responses
-- precede the processed frontier, and both precede the local write callback.
exchange :: [Word32] -> [[Word32]] -> (C.Instant C.Host,Owner.Session link event sensor device a)
    -> IO (C.Instant C.Host,Owner.Session link event sensor device a)
exchange expected reports (at,state) = do
    (output,writing) <- issue expected (at,state)
    bytes <- responseTo output reports
    let receivedAt = C.after (seconds (1/100)) at
        completedAt = C.after (seconds (2/100)) at
        (received,answered) = Owner.run writing (Owner.receive receivedAt bytes)
    _ <- right received
    check "processing does not erase an outstanding local write" (Owner.result answered == Nothing)
    let (callback,settled) = Owner.run answered (Owner.complete completedAt (Link.identifier output) Link.Submitted)
    _ <- right callback
    pure (C.after (seconds (3/100)) at,settled)

issue :: [Word32] -> (C.Instant C.Host,Owner.Session link event sensor device a)
    -> IO (Link.Output link,Owner.Session link event sensor device a)
issue expected (at,state) = do
    let (sent,writing) = Owner.run state (Owner.service at Replay.Contiguous)
    output <- right sent >>= \case Link.Emit value -> pure value; other -> fail (show other)
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    check "lifecycle emits the required ordered command" (W.payloadBytes (W.framePayload frame) == wire expected)
    pure (output,writing)

responseTo :: Link.Output link -> [[Word32]] -> IO B.ByteString
responseTo output reports = do
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    bodies <- right (traverse (W.payload . wire) reports)
    let frontier = W.nextSequence (W.frameSequence frame)
    pure (B.concat (map (W.encodeFrame . W.frame frontier) (bodies ++ [W.emptyPayload])))

fault :: Owner.Problem link -> [Word32] -> [[Word32]]
    -> (C.Instant C.Host,Owner.Session link event sensor device a) -> IO ()
fault expected command reports (at,state) = do
    (output,writing) <- issue command (at,state)
    bytes <- responseTo output reports
    let (_,received) = Owner.run writing (Owner.receive (C.after (seconds (1/100)) at) bytes)
        (callback,settled) = Owner.run received
            (Owner.complete (C.after (seconds (2/100)) at) (Link.identifier output) Link.Submitted)
    check "lifecycle failure survives callback settlement without releasing success"
        (callback == Left expected && Owner.failure settled == Just expected && Owner.result settled == Nothing)
