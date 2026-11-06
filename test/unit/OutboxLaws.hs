-- Author: Carter Schonwald
module OutboxLaws (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.ClockBounds qualified as ClockBounds
import Fleetholm.Runtime.Delivery qualified as Delivery
import Fleetholm.Runtime.Dispatch qualified as Dispatch
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as O
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Transmission qualified as Transmission

data Connection
data Device
type Session = Link.Session Connection Device Int
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds
check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

initial :: IO Session
initial = do
    capacity <- right (Reliable.limits 1 64)
    sequence0 <- right (W.sequenceNumber 0)
    baud <- right (Transmission.bitRate 250000)
    config <- right (RoundTrip.config RoundTrip.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    pure (Link.start capacity sequence0 baud config (host 0))

emitted :: Either (Link.Problem Connection) (Link.Decision Connection) -> IO (Link.Output Connection)
emitted result = right result >>= \case
    Link.Emit output -> pure output
    other -> fail ("expected output: " ++ show other)

run :: IO ()
run = do
    session <- initial
    body <- right (W.payload (B.singleton 42))
    let queue = O.enqueue body [] 2 (O.enqueue body [] 1 O.empty)
        ((idle,empty),untouched) = Link.run session (O.publish (host 0) O.empty)
    check "empty publication neither issues nor changes link ownership"
        (idle == Right Link.NoOutput && O.pending empty == [] && untouched == session)
    check "enqueue preserves publication order" (O.pending queue == [1,2])
    let ((first,remaining),writing) = Link.run session (O.publish (host 0) queue)
    output <- emitted first
    check "emit transfers exactly the head item to link ownership"
        (O.pending remaining == [2] && map snd (Link.pending writing) == [1])
    let ((busy,retained),stillWriting) = Link.run writing (O.publish (host 0) remaining)
    check "in-flight write cannot consume the next outbox item"
        (busy == Right Link.AwaitCompletion && retained == remaining && stillWriting == writing)
    let (completed,ready) = Link.run writing (Link.complete (Link.finishes output) (Link.identifier output) Link.Written)
    _ <- right completed
    let ((credit,unissued),full) = Link.run ready (O.publish (Link.finishes output) remaining)
    check "write completion does not release frame credit or consume unsent work"
        (case credit of Left (Link.Credit _) -> unissued == remaining && full == ready; _ -> False)
    ackSequence <- right (W.sequenceNumber 1)
    ackBody <- right (W.payload B.empty)
    let ack = W.encodeFrame (W.frame ackSequence ackBody)
        (receipt,available) = Link.run full (Link.receive (host (1/1000)) ack)
    _ <- right receipt
    let ((second,drained),two) = Link.run available (O.publish (host (1/1000)) unissued)
    _ <- emitted second
    check "acknowledgement enables the retained next item exactly once"
        (O.pending drained == [] && map snd (Link.pending two) == [2])
    timing session body
    recovery session body queue
    arbitration body
    putStrLn "outbox: FIFO ownership transfer, write/credit waits, deferred and expired windows, and partial-write recovery retain unsent work"

timing :: Session -> W.Payload -> IO ()
timing session body = do
    rate <- right (C.rate 1000000)
    band <- right (ClockBounds.rateBand rate rate)
    observation <- right (ClockBounds.observation (host 0) (host 0) (C.tickPosition 0) (C.tickPosition 0))
    target <- right (Delivery.window (C.tick 1000) (C.tick 2000))
    window <- right (Dispatch.dispatch Dispatch.ContinuousCoordinate (ClockBounds.begin band observation) mempty target)
    let queue = O.enqueue body [] 2 (O.enqueue body [window] 1 O.empty)
        ((wait,retained),deferred) = Link.run session (O.publish (host 0) queue)
    check "future window retains the head and does not issue a ticket"
        (wait == Right (Link.WaitUntil (host (1/1000))) && retained == queue && null (Link.pending deferred))
    let ((sent,remaining),_) = Link.run deferred (O.publish (host (1/1000)) retained)
    _ <- emitted sent
    check "deferred head is consumed only when emitted" (O.pending remaining == [2])
    let ((expired,unchanged),failed) = Link.run session (O.publish (host (3/1000)) queue)
    check "expired head is retained and later ready work cannot overtake it"
        (case expired of Left (Link.Timing _) -> unchanged == queue && null (Link.pending failed); _ -> False)

recovery :: Session -> W.Payload -> O.Outbox Device Int -> IO ()
recovery session _body queue = do
    let ((first,remaining),writing) = Link.run session (O.publish (host 0) queue)
    output <- emitted first
    let (failed,broken) = Link.run writing (Link.complete (host (1/10000)) (Link.identifier output) Link.Failed)
    _ <- right failed
    let ((blocked,retained),waiting) = Link.run broken (O.publish (host (1/10000)) remaining)
    check "failed write remains a replay obligation and never re-enters the outbox"
        (blocked == Left Link.RecoveryRequired && retained == remaining
            && map snd (Link.pending waiting) == [1] && O.pending retained == [2])
    (at,token) <- case Link.nextWake waiting of
        Just (Link.RetryWake time alarm) -> pure (time,alarm)
        other -> fail ("missing retry: " ++ show other)
    let (retrying,replaying) = Link.run waiting (Link.retry at token Replay.Paced)
    sync <- emitted retrying
    let ((busy,same),_) = Link.run replaying (O.publish at retained)
    check "replay output cannot consume an original outbox item"
        (busy == Right Link.AwaitCompletion && same == retained)
    let (completed,between) = Link.run replaying (Link.complete (Link.finishes sync) (Link.identifier sync) Link.Written)
    _ <- right completed
    let ((deferred,stillRetained),_) = Link.run between (O.publish (Link.finishes sync) retained)
    check "queued replay part retains the original outbox head"
        (case deferred of Right (Link.WaitUntil _) -> stillRetained == retained; _ -> False)

arbitration :: W.Payload -> IO ()
arbitration body = do
    capacity <- right (Reliable.limits 2 128)
    sequence0 <- right (W.sequenceNumber 0)
    baud <- right (Transmission.bitRate 250000)
    config <- right (RoundTrip.config RoundTrip.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    let session = Link.start capacity sequence0 baud config (host 0) :: Session
        queue = O.enqueue body [] 2 (O.enqueue body [] 1 O.empty)
        ((first,remaining),writing) = Link.run session (O.service (host 0) Replay.Contiguous queue)
    output <- emitted first
    let (completed,ready) = Link.run writing (Link.complete (Link.finishes output) (Link.identifier output) Link.Written)
    _ <- right completed
    at <- case Link.nextWake ready of
        Just (Link.RetryWake time _) -> pure time
        other -> fail ("missing due retry: " ++ show other)
    -- Credit is available for item 2: choosing replay here is real arbitration,
    -- not an accidental consequence of a full ledger.
    let ((retrying,retained),replaying) = Link.run ready (O.service at Replay.Contiguous remaining)
    retry <- emitted retrying
    check "due replay precedes new publication without consuming its head"
        (retained == remaining && Link.bytes retry == B.singleton 126 <> Link.bytes output
            && map snd (Link.pending replaying) == [1])
    let ((busy,same),_) = Link.run replaying (O.service at Replay.Contiguous remaining)
    check "active replay preserves single output ownership"
        (busy == Right Link.AwaitCompletion && same == remaining)
    let ((second,drained),two) = Link.run ready
            (O.service (Link.finishes output) Replay.Contiguous remaining)
    _ <- emitted second
    check "future retry does not prevent ready original publication"
        (null (O.pending drained) && map snd (Link.pending two) == [1,2])
    let ((emptyRetry,empty),_) = Link.run ready (O.service at Replay.Contiguous O.empty)
    _ <- emitted emptyRetry
    check "empty outbox still services issued replay obligations" (null (O.pending empty))
    let ((paced,kept),syncing) = Link.run ready (O.service at Replay.Paced remaining)
    sync <- emitted paced
    check "paced retry starts with sync and retains unsent work"
        (Link.bytes sync == B.singleton 126 && kept == remaining)
    let (done,between) = Link.run syncing (Link.complete (Link.finishes sync) (Link.identifier sync) Link.Written)
    _ <- right done
    next <- case Link.nextWake between of
        Just (Link.WriteWake time) -> pure time
        other -> fail ("missing paced part: " ++ show other)
    let ((continued,stillKept),_) = Link.run between (O.service next Replay.Contiguous kept)
    frame <- emitted continued
    check "queued replay retains its chosen plan and precedes originals"
        (Link.bytes frame == Link.bytes output && stillKept == remaining)
