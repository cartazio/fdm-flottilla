-- Author: Carter Schonwald
module RetryLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Retry qualified as T
import Fleetholm.Runtime.RoundTrip qualified as E
import Fleetholm.Runtime.Replay qualified as P
import Fleetholm.Runtime.Transmission qualified as X
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (foldM, forM_, unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.List (isPrefixOf)
import Text.Read (readMaybe)

data Link
data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Integer -> C.Instant C.Host
host n = C.hostTime (seconds (fromInteger n/1000))
alarm :: T.State Link -> IO (T.Alarm Link)
alarm = maybe (fail "expected armed retry") pure . T.armed

issue :: R.State Link Int -> IO (R.State Link Int)
issue state = do
    body <- right (W.payload (B.singleton 42))
    snd <$> right (R.issue body 0 state)

ack :: Integer -> R.State Link Int -> IO (R.Receipt Link Int,R.State Link Int)
ack n state = do
    seqValue <- right (W.sequenceNumber (fromInteger (n `mod` 16)))
    empty <- right (W.payload B.empty)
    right (R.receive (W.frame seqValue empty) state)

run :: IO ()
run = do
    capacity <- right (R.limits 12 1024)
    seq0 <- right (W.sequenceNumber 0)
    let empty = R.start capacity seq0 :: R.State Link Int
    pending <- issue empty
    let initial = T.arm (host 25) T.empty
    old <- alarm initial
    check "early callback is not due" (T.due (host 24) old initial == Nothing)
    check "timeout is due at its exact deadline" (T.due (host 25) old initial == Just T.Timeout)
    let cancelled = T.cancel initial
        replaced = T.arm (host 25) cancelled
    fresh <- alarm replaced
    check "same deadline does not revive a stale callback"
        (old /= fresh && T.due (host 100) old replaced == Nothing && T.due (host 25) fresh replaced == Just T.Timeout)
    check "cancelled callback cannot fire" (T.due (host 100) old cancelled == Nothing)
    check "empty ledger cannot commit retry" (isLeft (T.attempted (host 25) fresh (host 50) empty replaced))
    check "next alarm must be later than attempt" (isLeft (T.attempted (host 25) fresh (host 25) pending replaced))
    (cause,after) <- right (T.attempted (host 25) fresh (host 50) pending replaced)
    check "attempt consumes the alarm once" (cause == T.Timeout && isLeft (T.attempted (host 25) fresh (host 50) pending after))
    generationLaws pending
    suppression
    integration
    native
    putStrLn "retry: generation invalidation, exact wake boundary, single consumption, 256 replacement/cancellation histories, NAK suppression across wraps and admitted-replay/RTT composition passed"

generationLaws :: R.State Link Int -> IO ()
generationLaws pending = forM_ (sequences 8 [False,True]) $ \actions -> do
    _ <- foldM (\(state,oldTokens) action -> do
        let next = if action then T.arm (host 25) state else T.cancel state
        forM_ oldTokens $ \token -> check "all replaced generations remain stale" (T.due (host 100) token next == Nothing)
        case T.armed next of
            Nothing -> pure (next,oldTokens)
            Just token -> do
                (_,consumed) <- right (T.attempted (host 25) token (host 50) pending next)
                check "consumption invalidates selected generation" (T.due (host 100) token consumed == Nothing)
                pure (next,token:oldTokens)) (T.empty,[]) actions
    pure ()

suppression :: IO ()
suppression = do
    capacity <- right (R.limits 12 1024)
    seq14 <- right (W.sequenceNumber 14)
    initial <- foldM (\s _ -> issue s) (R.start capacity seq14 :: R.State Link Int) [1..4::Int]
    (first,seen) <- ack 14 initial
    let normal = T.requestFast (host 1) first seen (T.arm (host 25) T.empty)
    normalAlarm <- alarm normal
    check "first empty ACK is not a NAK" (T.reason normalAlarm == T.Timeout)
    (duplicate,same) <- ack 14 seen
    let requested = T.requestFast (host 2) duplicate same normal
    fast <- alarm requested
    check "duplicate ACK schedules fast retry" (T.due (host 2) fast requested == Just T.NegativeAcknowledgement)
    check "duplicate NAK does not churn an already pending alarm"
        (T.requestFast (host 3) duplicate same requested == requested)
    (_,retried) <- right (T.attempted (host 3) fast (host 28) same requested)
    check "same frontier suppressed after fast replay" (T.requestFast (host 4) duplicate same retried == retried)
    (progress,advanced) <- ack 15 same
    let restarted = T.requestFast (host 5) progress advanced (T.arm (host 30) retried)
    (again,advanced') <- ack 15 advanced
    let second = T.requestFast (host 6) again advanced' restarted
    secondAlarm <- alarm second
    check "new frontier may request second fast retry" (T.reason secondAlarm == T.NegativeAcknowledgement)
    (_,twice) <- right (T.attempted (host 6) secondAlarm (host 31) advanced' second)
    (more,wrapped) <- ack 16 advanced'
    let waiting = T.requestFast (host 7) more wrapped (T.arm (host 32) twice)
    (third,wrapped') <- ack 16 wrapped
    check "second fast replay suppresses remaining old batch even across wrap"
        (T.requestFast (host 8) third wrapped' waiting == waiting)
    timeoutAlarm <- alarm waiting
    (_,timedOut) <- right (T.attempted (host 32) timeoutAlarm (host 82) wrapped' waiting)
    (complete,done) <- ack 18 wrapped'
    let idle = T.requestFast (host 33) complete done (T.cancel timedOut)
    check "full acceptance cancels timer without a sync-only retry" (T.armed idle == Nothing)
    nextBatch <- issue =<< issue done
    (newProgress,newSeen) <- ack 19 nextBatch
    let nextTimer = T.requestFast (host 34) newProgress newSeen (T.arm (host 60) idle)
    (newNak,newSeen') <- ack 19 newSeen
    check "progress beyond suppression frontier re-enables NAK"
        (fmap T.reason (T.armed (T.requestFast (host 35) newNak newSeen' nextTimer)) == Just T.NegativeAcknowledgement)

integration :: IO ()
integration = do
    capacity <- right (R.limits 12 1024)
    sequence' <- right (W.sequenceNumber 0)
    body <- right (W.payload (B.singleton 42))
    (entry,pending) <- right (R.issue body () (R.start capacity sequence' :: R.State Link ()))
    config <- right (E.config E.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    baud <- right (X.bitRate 250000)
    let estimate = E.start config
        probe = E.transmitted entry (host 0) E.noSample
        state = T.arm (host 25) T.empty
    token <- alarm state
    -- Planning is pure and precedes committing the retry. No OS write occurs.
    planned <- right (P.plan P.Contiguous baud (host 25) (const []) pending :: Either (P.Failure Link) (Maybe (P.Plan Link Device ())))
    replay <- maybe (fail "expected replay") pure planned
    let backedOff = E.backoff estimate
        nextWake = C.after (E.timeout backedOff) (P.finishedAt replay)
    (cause,updated) <- right (T.attempted (P.syncAt replay) token nextWake pending state)
    newAlarm <- alarm updated
    check "timeout retry arms after full admitted burst plus backed-off timeout"
        (cause == T.Timeout && T.wakeAt newAlarm == nextWake && E.timeout backedOff == seconds (50/1000))
    seq1 <- right (W.sequenceNumber 1)
    empty <- right (W.payload B.empty)
    (receipt,_) <- right (R.receive (W.frame seq1 empty) pending)
    check "attempted replay invalidates the prior RTT probe"
        (E.acknowledged (host 30) receipt (E.replayed probe) == Right (Nothing,E.noSample))

type Reference = (Integer,[(Int,Integer,Int,Integer,Integer,Double)])

native :: IO ()
native = do
    cases <- readFile "research/generated/retry_reference_v1_20261105T044808NYC_8eadc9c70583.txt"
        >>= traverse (maybe (fail "invalid retry fixture") pure . readMaybe)
            . filter (not . isPrefixOf "#") . lines
    check "native retry corpus complete" (length cases == 48 && sum (map (length . snd) cases) == 3840)
    forM_ cases compareNative
    putStrLn "retry native: 48 traces / 3840 transitions match extracted NAK/retry branches for alarm kind and timeout backoff; timer deadlines, queue operations and progress rearming are modeled"

compareNative :: Reference -> IO ()
compareNative (initial,actions) = do
    capacity <- right (R.limits 12 1024)
    seqValue <- right (W.sequenceNumber (fromInteger initial))
    config <- right (E.config E.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    _ <- foldM step (R.start capacity seqValue,T.empty,E.start config,host 0) actions
    pure ()
  where
    step (ledger,timer,estimate,previousTime) (operation,argument,nativeKind,_,_,nativeTimeout) = do
        let now = C.after (seconds (1/1000)) previousTime
            deadline = C.after (E.timeout estimate) now
        (nextLedger,nextTimer,nextEstimate,eventTime) <- case operation of
            0 -> do
                next <- foldM (\state _ -> issue state) ledger [1..argument]
                pure (next,if null (R.pending ledger) then T.arm deadline timer else timer,estimate,now)
            1 -> do
                (receipt,next) <- ack argument ledger
                let progressed = R.nextUnaccepted next /= R.nextUnaccepted ledger
                    rearmed | not progressed = timer
                            | null (R.pending next) = T.cancel timer
                            | otherwise = T.arm deadline timer
                pure (next,T.requestFast now receipt next rearmed,estimate,now)
            2 -> do
                token <- alarm timer
                let at = max now (T.wakeAt token)
                    updatedEstimate = case T.reason token of T.Timeout -> E.backoff estimate; T.NegativeAcknowledgement -> estimate
                (_,next) <- right (T.attempted at token (C.after (E.timeout updatedEstimate) at) ledger timer)
                pure (ledger,next,updatedEstimate,at)
            _ -> fail "unknown retry operation"
        let kind = maybe 0 (\token -> case T.reason token of T.Timeout -> 1; T.NegativeAcknowledgement -> 2) (T.armed nextTimer)
        check "native retry alarm kind" (kind == nativeKind)
        check "native retry timeout backoff" (abs (fromRational (inSeconds (E.timeout nextEstimate))-nativeTimeout) <= 1e-12)
        pure (nextLedger,nextTimer,nextEstimate,eventTime)

sequences :: Int -> [a] -> [[a]]
sequences 0 _ = [[]]
sequences n alphabet = [x:xs | x <- alphabet, xs <- sequences (n-1) alphabet]
