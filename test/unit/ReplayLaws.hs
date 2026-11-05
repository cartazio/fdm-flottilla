-- Author: Carter Schonwald
module ReplayLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as B
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Runtime.Dispatch qualified as S
import Fleetholm.Mechanics
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Replay qualified as P
import Fleetholm.Runtime.Transmission qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (foldM, forM_, unless)
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Data.List.NonEmpty qualified as NE

data Link
data Device
type Raw = (Integer,Integer,S.Boundary)
type Metadata = ([Raw],[S.Window Device])

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Integer -> C.Instant C.Host
host n = C.hostTime (seconds (fromInteger n/100000))
coordinate :: C.Instant C.Host -> Rational
coordinate = (*100000) . inSeconds . C.timeCoordinate

window :: Raw -> IO (S.Window Device)
window (lo,hi,boundary) = do
    rate <- right (C.rate 100000)
    band <- right (B.rateBand rate rate)
    observation <- right (B.observation (host 0) (host 0) (C.tickPosition 0) (C.tickPosition 0))
    let (meaning,upper) = case boundary of S.Inclusive -> (S.ContinuousCoordinate,hi); S.Exclusive -> (S.FloorCounter,hi-1)
    target <- right (D.window (C.tick lo) (C.tick upper))
    right (S.dispatch meaning (B.begin band observation) mempty target)

ledger :: [Raw] -> [Raw] -> Int -> Int -> IO (R.State Link Metadata)
ledger first second firstPayload secondPayload = do
    capacity <- right (R.limits 12 1024)
    sequence' <- right (W.sequenceNumber 0)
    a <- traverse window first
    b <- traverse window second
    payloadA <- right (W.payload (BS.replicate firstPayload 42))
    payloadB <- right (W.payload (BS.replicate secondPayload 43))
    (_,one) <- right (R.issue payloadA (first,a) (R.start capacity sequence'))
    snd <$> right (R.issue payloadB (second,b) one)

run :: IO ()
run = do
    rate <- right (T.bitRate 1000000)
    let alternatives = [[],[(0,30,S.Inclusive)],[(0,8,S.Inclusive)],[(0,8,S.Exclusive)],
            [(5,12,S.Inclusive)],[(12,20,S.Exclusive)],[(7,7,S.Inclusive)],
            [(0,6,S.Inclusive),(8,12,S.Inclusive)]]
    forM_ alternatives $ \first -> forM_ alternatives $ \second ->
        forM_ [0,3,10] $ \available -> forM_ [0,2] $ \a -> forM_ [0,2] $ \b -> do
            state <- ledger first second a b
            forM_ [P.Contiguous,P.Paced] $ \mode -> do
                let n = toInteger (a+5)
                    m = toInteger (b+5)
                    allowed t = all (\(lo,hi,boundary) -> t >= lo && case boundary of S.Inclusive -> t <= hi; S.Exclusive -> t < hi)
                    oracle = case mode of
                        P.Contiguous -> [[start+1,start+1+n] | start <- [available..30], allowed (start+1) first, allowed (start+1+n) second]
                        P.Paced -> [[x,y] | x <- [available+1..30], y <- [x+n..30], allowed x first, allowed y second]
                    planned = P.plan mode rate (host available) snd state
                case (oracle,planned) of
                    ([],Left _) -> pure ()
                    (expected:_,Right (Just result)) -> do
                        let attempts = NE.toList (P.attempts result)
                            starts = map (coordinate . P.startsAt) attempts
                        check "replay chooses independently enumerated earliest schedule" (starts == map fromInteger expected)
                        check "replay keeps original tickets, payloads and metadata" (map P.entry attempts == R.pending state)
                        check "writes preserve exact cached replay bytes"
                            (Just (BS.concat (map snd (NE.toList (P.writes result)))) == R.replayBytes state)
                        check "finish includes final frame service"
                            (coordinate (P.finishedAt result) == fromInteger (last expected+m))
                        check "all planned frame constraints hold" (all (\attempt -> all (S.contains (P.startsAt attempt)) (P.constraints attempt)) attempts)
                        check "write batching reflects the chosen policy"
                            (NE.length (P.writes result) == case mode of P.Contiguous -> 1; P.Paced -> 3)
                    _ -> fail ("replay feasibility differs from exhaustive oracle: " ++ show (mode,first,second,available,a,b,oracle,planned))
    boundaries rate
    intervalLaws
    physical
    putStrLn "replay: 1536 policy/case comparisons against exhaustive schedules; timing intersections, cached bytes, sync service, partial ACK, pacing/burst witnesses and 250 kbaud / 12 MHz dispatch composition passed"

boundaries :: T.BitRate -> IO ()
boundaries rate = do
    state <- ledger [(0,8,S.Inclusive)] [(20,25,S.Inclusive)] 1 1
    check "one contiguous burst cannot satisfy separated windows" (isLeft (P.plan P.Contiguous rate (host 0) snd state))
    paced <- right (P.plan P.Paced rate (host 0) snd state)
    check "paced replay can satisfy the same windows"
        (fmap (map (coordinate . P.startsAt) . NE.toList . P.attempts) paced == Just [1,20])
    forM_ [P.Contiguous,P.Paced] $ \mode -> check "expired windows reject replay" (isLeft (P.plan mode rate (host 40) snd state))
    impossible <- ledger [(0,0,S.Inclusive)] [] 0 0
    check "leading sync has a real service cost" (isLeft (P.plan P.Paced rate (host 0) snd impossible))
    empty <- right (W.payload BS.empty)
    seq1 <- right (W.sequenceNumber 1)
    (_,suffix) <- right (R.receive (W.frame seq1 empty) state)
    resumed <- right (P.plan P.Contiguous rate (host 0) snd suffix)
    check "partial acceptance replans only the remaining original frame"
        (fmap (map (R.ticketNumber . R.ticket . P.entry) . NE.toList . P.attempts) resumed == Just [1])
    seq2 <- right (W.sequenceNumber 2)
    (_,done) <- right (R.receive (W.frame seq2 empty) suffix)
    check "no pending frames means no synchronization-only retry" (P.plan P.Paced rate (host 0) snd done == Right Nothing)
    check "zero-byte UART service is total" (T.serviceDuration (T.uart8N1Bytes rate BS.empty) == seconds 0)

intervalLaws :: IO ()
intervalLaws = do
    windows <- traverse window [(0,10,S.Inclusive),(0,10,S.Exclusive),(10,20,S.Inclusive),(4,8,S.Exclusive),(7,7,S.Inclusive)]
    forM_ windows $ \a -> forM_ windows $ \b -> forM_ [0..21] $ \t -> do
        check "window intersection is conjunction, including open boundaries"
            (either (const False) (S.contains (host t)) (S.intersect a b) == (S.contains (host t) a && S.contains (host t) b))
        forM_ [-5,0,5] $ \offset ->
            check "translation preserves membership"
                (S.contains (host (t+offset)) (S.shift (seconds (fromInteger offset/100000)) a) == S.contains (host t) a)

physical :: IO ()
physical = do
    baud <- right (T.bitRate 250000)
    clockRate <- right (C.rate 12000000)
    band <- right (B.rateBand clockRate clockRate)
    let origin = C.hostTime (seconds 100)
        atMicroseconds n = C.after (seconds (n/1000000)) origin
    observation <- right (B.observation origin origin (C.tickPosition 0) (C.tickPosition 0))
    let clocks = B.begin band observation :: B.Envelope Device
    capacity <- right (R.limits 12 1024)
    seq0 <- right (W.sequenceNumber 0)
    body <- right (W.payload (BS.singleton 42))
    let duration = T.serviceDuration (T.uart8N1Service baud (W.frame seq0 body))
    check "six-byte UART frame takes 240 microseconds" (duration == seconds (240/1000000))
    delay <- right (S.latency (add duration (seconds (100/1000000))) (add duration (seconds (300/1000000))))
    targets <- traverse (\(lo,hi) -> right (D.window (C.tick lo) (C.tick hi))) [(12000,48000),(36000,60000)]
    windows <- traverse (right . S.dispatch S.ContinuousCoordinate clocks delay) targets
    state <- foldM (\current target -> snd <$> right (R.issue body [target] current))
        (R.start capacity seq0 :: R.State Link [S.Window Device]) windows
    forM_ [P.Contiguous,P.Paced] $ \mode -> do
        planned <- right (P.plan mode baud origin id state)
        result <- maybe (fail "physical replay must have pending frames") pure planned
        let attempts = NE.toList (P.attempts result)
            expected = case mode of P.Contiguous -> [2420,2660]; P.Paced -> [660,2660]
        check "physical policies choose exact frame start times"
            (map P.startsAt attempts == map atMicroseconds expected)
        forM_ (zip attempts targets) $ \(attempt,target) ->
            forM_ [100,200,300] $ \tailDelay -> do
                let arrival = C.after (seconds (tailDelay/1000000)) (P.endsAt attempt)
                    ticks = 12000000*inSeconds (C.elapsed arrival origin)
                check "serialized replay meets original device arrival windows"
                    (ticks >= fromInteger (C.tickCount (D.earliest target)) && ticks <= fromInteger (C.tickCount (D.latest target)))
