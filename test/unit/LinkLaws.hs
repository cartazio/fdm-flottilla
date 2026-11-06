-- Author: Carter Schonwald
module LinkLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as K
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Runtime.Dispatch qualified as A
import Fleetholm.Runtime.Link qualified as L
import Fleetholm.Mechanics
import Fleetholm.Runtime.Replay qualified as P
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.RoundTrip qualified as E
import Fleetholm.Runtime.Stream qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Runtime.Transmission qualified as X
import Control.Monad (unless, forM_, foldM)
import Data.ByteString qualified as B

data Link
data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

initial :: IO (L.Session Link Device Int)
initial = do
    capacity <- right (R.limits 12 1024)
    seq0 <- right (W.sequenceNumber 0)
    baud <- right (X.bitRate 250000)
    configuration <- right (E.config E.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    pure (L.start capacity seq0 baud configuration (host 0))

output :: Either (L.Problem Link) (L.Decision Link) -> IO (L.Output Link)
output value = right value >>= \case
    L.Emit result -> pure result
    other -> fail ("expected output: " ++ show other)

ackBytes :: Int -> IO B.ByteString
ackBytes n = do
    sequence' <- right (W.sequenceNumber (fromIntegral n))
    body <- right (W.payload B.empty)
    pure (W.encodeFrame (W.frame sequence' body))

run :: IO ()
run = do
    state <- initial
    body <- right (W.payload (B.singleton 42))
    buffered body
    let (sent,one) = L.run state (L.send (host 0) body [] 7)
    first <- output sent
    check "original output includes the whole frame" (B.length (L.bytes first) == 6 && L.finishes first == host (240/1000000))
    let (wrongCompletion,stillWriting) = L.run one (L.complete (host 0) (L.identifier first) L.Submitted)
    check "submission cannot attest scheduled service"
        (wrongCompletion == Left L.CompletionMismatch && L.activeOutput stillWriting == Just first)
    let (blocked,same) = L.run one (L.send (host 0) body [] 8)
    check "one write in flight, no accidental extra issue" (blocked == Right L.AwaitCompletion && length (L.pending same) == 1)
    ack1 <- ackBytes 1
    let (received,seen) = L.run same (L.receive (host (300/1000000)) ack1)
    notices <- right received
    check "ACK before completion callback is retained" (any (\case L.Accepted _ 7 -> True; _ -> False) notices && null (L.pending seen))
    let (completed,done) = L.run seen (L.complete (host (400/1000000)) (L.identifier first) L.Written)
    _ <- right completed
    check "late completion cannot arm a sample for an accepted ticket" (E.statistics (L.estimate done) == Nothing && L.nextWake done == Nothing)
    let (duplicate,_) = L.run done (L.complete (host (400/1000000)) (L.identifier first) L.Written)
    check "duplicate write completion rejected" (duplicate == Left L.StaleCompletion)
    let ((secondResult,backward),two) = L.run done $ do
            a <- L.send (host (400/1000000)) body [] 8
            b <- L.receive (host 0) ack1
            pure (a,b)
    _ <- output secondResult
    check "failure does not roll back an earlier attempted output"
        (case backward of Left (L.ClockRegressed _ _) -> length (L.pending two) == 1; _ -> False)
    recovery body
    admission body
    paced body
    observations body
    simulation
    putStrLn "link: single output ownership, ACK/completion races, stale completions, retained effects, partial-write recovery, deadline suspension, paced cancellation/revalidation, diagnostics, RTT sampling and 64-frame loss/replay peer simulation passed"

recovery :: W.Payload -> IO ()
recovery body = do
    state <- initial
    let (sent,one) = L.run state (L.send (host 0) body [] 9)
    original <- output sent
    let (failed,broken) = L.run one (L.complete (host (100/1000000)) (L.identifier original) L.Failed)
    _ <- right failed
    let (blocked,_) = L.run broken (L.send (host (100/1000000)) body [] 10)
    check "partial write requires replay before further original frames" (blocked == Left L.RecoveryRequired)
    token <- case L.nextWake broken of
        Just (L.RetryWake _ alarm) -> pure alarm
        other -> fail ("expected retry wake: " ++ show other)
    let (retrying,retried) = L.run broken (L.retry (host (25100/1000000)) token P.Contiguous)
    replay <- output retrying
    check "replay preserves original bytes with sync prefix" (L.bytes replay == B.singleton 126 <> L.bytes original)
    check "timeout backoff committed with the retry" (E.timeout (L.estimate retried) == seconds (50/1000))
    let (finished,flushed) = L.run retried (L.complete (L.finishes replay) (L.identifier replay) L.Written)
    _ <- right finished
    ack1 <- ackBytes 1
    let (received,accepted) = L.run flushed (L.receive (host (26/1000)) ack1)
    _ <- right received
    check "retry response does not fabricate an RTT sample" (E.statistics (L.estimate accepted) == Nothing)
    let (stale,_) = L.run accepted (L.retry (host 1) token P.Contiguous)
    check "old callback cannot replay an accepted frame" (stale == Right L.NoOutput && L.nextWake accepted == Nothing)

buffered :: W.Payload -> IO ()
buffered body = do
    capacity <- right (R.limits 12 1024)
    seq0 <- right (W.sequenceNumber 0)
    baud <- right (X.bitRate 250000)
    configuration <- right (E.config E.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    let state = L.startBuffered capacity seq0 baud configuration (host 0) :: L.Session Link Device Int
    bounded <- window 0 10000
    let (refused,unissued) = L.run state (L.send (host 0) body [bounded] 1)
    check "buffered transport refuses timing guarantees before issuing any bytes"
        (refused == Left L.UnverifiedTiming && null (L.pending unissued) && L.activeOutput unissued == Nothing)
    let (sent,writing) = L.run state (L.send (host 0) body [] 2)
    first <- output sent
    check "output carries the buffered submission contract" (L.serviceMode first == L.Buffered)
    let (wrong,_) = L.run writing (L.complete (L.finishes first) (L.identifier first) L.Written)
    check "buffered sessions cannot fabricate a timed completion" (wrong == Left L.CompletionMismatch)
    let (completed,submitted) = L.run writing (L.complete (host 0) (L.identifier first) L.Submitted)
    _ <- right completed
    check "submission may complete before nominal serialization without retiring the command"
        (L.activeOutput submitted == Nothing && length (L.pending submitted) == 1)
    ack <- ackBytes 1
    let (received,accepted) = L.run submitted (L.receive (host (1/1000)) ack)
    _ <- right received
    check "submission and ACK do not invent a wire-completion RTT sample"
        (null (L.pending accepted) && E.statistics (L.estimate accepted) == Nothing)

window :: Integer -> Integer -> IO (A.Window Device)
window lo hi = do
    rate <- right (C.rate 1000000)
    band <- right (K.rateBand rate rate)
    observation <- right (K.observation (host 0) (host 0) (C.tickPosition 0) (C.tickPosition 0))
    target <- right (D.window (C.tick lo) (C.tick hi))
    right (A.dispatch A.ContinuousCoordinate (K.begin band observation) mempty target)

admission :: W.Payload -> IO ()
admission body = do
    state <- initial
    later <- window 1000 10000
    let (wait,unissued) = L.run state (L.send (host 0) body [later] 1)
    check "deferred original send allocates no ticket" (wait == Right (L.WaitUntil (host (1/1000))) && null (L.pending unissued))
    early <- window 0 1000
    let (sent,one) = L.run state (L.send (host 0) body [early] 2)
    first <- output sent
    let (completed,ready) = L.run one (L.complete (L.finishes first) (L.identifier first) L.Written)
    _ <- right completed
    token <- case L.nextWake ready of Just (L.RetryWake _ alarm) -> pure alarm; _ -> fail "missing retry"
    let (failed,halted) = L.run ready (L.retry (host (25240/1000000)) token P.Contiguous)
    check "expired obligation suspends output and cancels retry loop"
        (case failed of Left (L.ReplayTiming _) -> L.stopped halted /= Nothing && L.nextWake halted == Nothing; _ -> False)
    ack1 <- ackBytes 1
    let (received,settled) = L.run halted (L.receive (host (26/1000)) ack1)
    _ <- right received
    check "suspended owner still processes ACKs" (null (L.pending settled))
    let (stillStopped,_) = L.run settled (L.send (host (27/1000)) body [] 3)
    check "ACK does not silently resume a suspended session" (stillStopped == Left L.OutputSuspended)

paced :: W.Payload -> IO ()
paced body = do
    state <- initial
    bounds <- window 0 30000
    let (sent1,one) = L.run state (L.send (host 0) body [bounds] 1)
    first <- output sent1
    let (done1,free) = L.run one (L.complete (L.finishes first) (L.identifier first) L.Written)
    _ <- right done1
    let (sent2,two) = L.run free (L.send (L.finishes first) body [bounds] 2)
    second <- output sent2
    let (done2,ready) = L.run two (L.complete (L.finishes second) (L.identifier second) L.Written)
    _ <- right done2
    token <- case L.nextWake ready of Just (L.RetryWake _ alarm) -> pure alarm; _ -> fail "missing paced wake"
    let (started,syncing) = L.run ready (L.retry (host (25240/1000000)) token P.Paced)
    sync <- output started
    check "paced replay releases sync separately" (L.bytes sync == B.singleton 126)
    ack1 <- ackBytes 1
    let (seen,advanced) = L.run syncing (L.receive (host (25260/1000000)) ack1)
    _ <- right seen
    let (doneSync,between) = L.run advanced (L.complete (L.finishes sync) (L.identifier sync) L.Written)
    _ <- right doneSync
    let (waiting,_) = L.run between (L.continue (L.finishes sync))
    check "accepted queued frame is skipped" (waiting == Right (L.WaitUntil (host (25520/1000000))))
    let (next,writing) = L.run between (L.continue (host (25520/1000000)))
    replayedSecond <- output next
    check "remaining paced write retains second frame bytes" (L.bytes replayedSecond == L.bytes second)
    let (doneSecond,finished) = L.run writing (L.complete (L.finishes replayedSecond) (L.identifier replayedSecond) L.Written)
    _ <- right doneSecond
    ack2 <- ackBytes 2
    let (settled,empty) = L.run finished (L.receive (host (26/1000)) ack2)
    _ <- right settled
    check "paced replay drains without leftover output" (L.nextWake empty == Nothing && null (L.pending empty))
    let (missed,suspended) = L.run between (L.continue (host (40/1000)))
    check "paced release rechecks timing after driver delay"
        (case missed of Left (L.Timing _) -> L.stopped suspended /= Nothing && L.nextWake suspended == Nothing; _ -> False)

observations :: W.Payload -> IO ()
observations body = do
    state <- initial
    let (sent,one) = L.run state (L.send (host 0) body [] 17)
    first <- output sent
    let (completed,ready) = L.run one (L.complete (host (400/1000000)) (L.identifier first) L.Written)
    _ <- right completed
    badAck <- ackBytes 3
    seq1 <- right (W.sequenceNumber 1)
    responseBody <- right (W.payload (B.singleton 99))
    let response = W.encodeFrame (W.frame seq1 responseBody)
        incoming = B.pack [0,126] <> badAck <> response <> response
        (received,seen) = L.run ready (L.receive (host (1/1000)) incoming)
    notices <- right received
    check "framing and out-of-window diagnostics survive later valid frames"
        (any (\case L.Framing _ -> True; _ -> False) notices && any (\case L.InvalidFrame _ _ -> True; _ -> False) notices)
    check "data responses preserve repeated payloads independently of acceptance"
        (length [() | L.Accepted _ 17 <- notices] == 1 && length [() | L.Response _ <- notices] == 2)
    check "original transmission supplies a real timing sample"
        (fmap E.mean (E.statistics (L.estimate seen)) == Just (seconds (760/1000000)))
    forM_ [0..B.length incoming] $ \cut -> do
        let ((prefix,suffix),split) = L.run ready $ do
                a <- L.receive (host (1/1000)) (B.take cut incoming)
                b <- L.receive (host (1/1000)) (B.drop cut incoming)
                pure (a,b)
        a <- right prefix
        b <- right suffix
        check "same-time read partitions preserve notices and owner state" (a++b == notices && split == seen)

-- Independent peer: accept only the expected four-bit host sequence. The
-- decoder is already checked against native framing; acceptance uses no ledger.
data Peer = Peer Integer [Int] S.State

peerInput :: B.ByteString -> Peer -> Peer
peerInput bytes (Peer expected accepted decoder) =
    let (events,next) = S.feed bytes decoder
        (frontier,values) = foldl' step (expected,accepted) events
    in Peer frontier values next
  where
    step (frontier,values) event = case event of
        S.Received _ frame | toInteger (W.sequenceValue (W.frameSequence frame)) == frontier `mod` 16 ->
            (frontier+1,values ++ map fromIntegral (B.unpack (W.payloadBytes (W.framePayload frame))))
        _ -> (frontier,values)

simulation :: IO ()
simulation = do
    state <- initial
    (_,Peer frontier values _,_) <- foldM batch (state,Peer 0 [] S.empty,host 0) [0..31::Int]
    check "peer accepts every payload exactly once over repeated wraps" (frontier == 64 && values == [0..63])
  where
    batch (state,peer,now) index = do
        firstBody <- right (W.payload (B.singleton (fromIntegral (2*index))))
        secondBody <- right (W.payload (B.singleton (fromIntegral (2*index+1))))
        let (a,one) = L.run state (L.send now firstBody [] (2*index))
        first <- output a
        let (firstDone,free) = L.run one (L.complete (L.finishes first) (L.identifier first) L.Written)
        _ <- right firstDone
        let (b,two) = L.run free (L.send (L.finishes first) secondBody [] (2*index+1))
        second <- output b
        let (secondDone,ready) = L.run two (L.complete (L.finishes second) (L.identifier second) L.Written)
            -- Lose the first frame; the peer sees and rejects the later one.
            advanced@(Peer expected _ _) = peerInput (L.bytes second) peer
            responseTime = C.after (seconds (1/1000)) (L.finishes second)
        _ <- right secondDone
        nak <- ackBytes (fromInteger (expected `mod` 16))
        let (nakResult,requested) = L.run ready (L.receive responseTime (nak <> nak))
        _ <- right nakResult
        let mode = if even index then P.Contiguous else P.Paced
        (replayed,peerAccepted,_) <- replay mode requested advanced
        -- Lose its ACK as well: replay again, now consisting of duplicates.
        (repeated,peerRepeated@(Peer received _ _),end) <- replay mode replayed peerAccepted
        receivedAck <- ackBytes (fromInteger (received `mod` 16))
        let at = C.after (seconds (1/1000)) end
            (answer,settled) = L.run repeated (L.receive at receivedAck)
        notices <- right answer
        check "owner accepts and notifies each batch once"
            ([v | L.Accepted _ v <- notices] == [2*index,2*index+1]
            && [v | L.NotificationReady _ v <- notices] == [2*index,2*index+1])
        check "replay settlement leaves neither pending data nor timer"
            (null (L.pending settled) && L.nextWake settled == Nothing && E.statistics (L.estimate settled) == Nothing)
        pure (settled,peerRepeated,C.after (seconds (1/1000)) at)

    replay mode state peer = case L.nextWake state of
        Just (L.RetryWake time token) -> do
            let (started,running) = L.run state (L.retry time token mode)
            first <- output started
            pump running first peer
        other -> fail ("missing simulated retry: " ++ show other)

    pump state write peer = do
        let nextPeer = peerInput (L.bytes write) peer
            (completed,free) = L.run state (L.complete (L.finishes write) (L.identifier write) L.Written)
        _ <- right completed
        case L.nextWake free of
            Just (L.WriteWake time) -> do
                let (next,running) = L.run free (L.continue time)
                following <- output next
                pump running following nextPeer
            _ -> pure (free,nextPeer,L.finishes write)
