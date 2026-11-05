-- Author: Carter Schonwald
module RoundTripLaws (run) where

import Fleetholm.Runtime.RoundTrip qualified as T
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Stream qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (foldM, forM_, unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.List (isPrefixOf)
import Data.Ratio ((%))
import Text.Read (readMaybe)

data Link
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

config :: T.Initialization -> IO T.Config
config initialization = right (T.config initialization (seconds (25%1000)) (seconds 5) (seconds (1%1000)))

run :: IO ()
run = do
    measured <- config T.MeasuredFirst
    inflated <- config T.TenfoldFirst
    first <- right (T.sample (seconds (3%1000)) (T.start measured))
    conservative <- right (T.sample (seconds (3%1000)) (T.start inflated))
    check "first-sample policies differ explicitly"
        (fmap T.mean (T.statistics first) == Just (seconds (3%1000))
        && fmap T.mean (T.statistics conservative) == Just (seconds (30%1000))
        && T.timeout first == seconds (25%1000) && T.timeout conservative == seconds (36%1000))
    check "invalid timing configuration accumulates independent faults"
        (case T.config T.MeasuredFirst (seconds 0) (seconds (-1)) (seconds 0) of
            Left faults -> length faults == 4
            Right _ -> False)
    check "negative RTT rejected" (isLeft (T.sample (seconds (-1)) first))
    forM_ [measured,inflated] $ \configuration ->
        forM_ (sequences 4 [0,1%1000,5%1000,50%1000]) $ \samples -> do
            _ <- foldM (\state delta -> do
                next <- right (T.sample (seconds delta) state)
                check "timeout stays within configured bounds" (T.timeout next >= seconds (25%1000) && T.timeout next <= seconds 5)
                case T.statistics next of
                    Nothing -> fail "a sample must establish statistics"
                    Just stats -> do
                        check "nonnegative statistics" (T.mean stats >= seconds 0 && T.deviation stats >= seconds 0)
                        case T.statistics state of
                            Nothing -> pure ()
                            Just old -> do
                                check "mean is convex in old estimate and sample"
                                    (T.mean stats >= min (T.mean old) (seconds delta) && T.mean stats <= max (T.mean old) (seconds delta))
                                check "deviation uses the previous mean"
                                    (inSeconds (T.deviation stats) == (3*inSeconds (T.deviation old) + abs (inSeconds (T.mean old)-delta))/4)
                let backed = T.backoff next
                check "backoff changes timeout only, monotonically to cap"
                    (T.statistics backed == T.statistics next && T.timeout backed == min (seconds 5) (scale 2 (T.timeout next)))
                pure next) (T.start configuration) samples
            pure ()
    zero <- right (T.sample (seconds 0) (T.start inflated))
    afterZero <- right (T.sample (seconds (8%1000)) zero)
    check "zero is a measurement, not an uninitialized sentinel"
        (fmap T.mean (T.statistics afterZero) == Just (seconds (1%1000)))
    check "backoff saturates" (T.timeout (iterate T.backoff first !! 12) == seconds 5)
    sampling
    native inflated
    putStrLn "roundtrip: first-sample bakeoff, 512 exact sample sequences, zero-valued initialization, backoff bounds and ticket-correlated sampling passed"

sampling :: IO ()
sampling = do
    limits <- right (R.limits 12 1024)
    seq0 <- right (W.sequenceNumber 0)
    body <- right (W.payload (B.singleton 42))
    (first,one) <- right (R.issue body () (R.start limits seq0 :: R.State Link ()))
    (second,two) <- right (R.issue body () one)
    let probe = T.transmitted second (host (2%1000))
            (T.transmitted first (host (1%1000)) T.noSample)
    seq2 <- right (W.sequenceNumber 2)
    let bytes = W.encodeFrame (W.frame seq2 body)
        (partial,decoder) = S.feed (B.take 2 bytes) S.empty
        (finished,_) = S.feed (B.drop 2 bytes) decoder
    check "incomplete ACK has no protocol effect" (null partial)
    incoming <- case finished of
        [S.Received _ frame] -> pure frame
        _ -> fail "complete ACK must decode exactly one frame"
    (receipt,accepted) <- right (R.receive incoming two)
    (observation,cleared) <- right (T.acknowledged (host (5%1000)) receipt probe)
    check "cumulative ACK measures the selected frame's own completion"
        (observation == Just (seconds (4%1000)) && cleared == T.noSample)
    check "ACK preceding completion rejected" (isLeft (T.acknowledged (host 0) receipt probe))
    check "replay invalidates ambiguous sample" (T.acknowledged (host (5%1000)) receipt (T.replayed probe) == Right (Nothing,T.noSample))
    empty <- right (W.payload B.empty)
    seq1 <- right (W.sequenceNumber 1)
    (earlier,_) <- right (R.receive (W.frame seq1 empty) two)
    let laterProbe = T.transmitted second (host (2%1000)) T.noSample
    check "accepting another ticket preserves the selected probe"
        (T.acknowledged (host (4%1000)) earlier laterProbe == Right (Nothing,laterProbe))
    (notification,_) <- right (R.receive (W.frame seq2 empty) accepted)
    check "notification eligibility is not a second timing sample"
        (T.acknowledged (host (6%1000)) notification cleared == Right (Nothing,T.noSample))
    (third,three) <- right (R.issue body () accepted)
    seq3 <- right (W.sequenceNumber 3)
    (fresh,_) <- right (R.receive (W.frame seq3 empty) three)
    let resumed = T.transmitted third (host (7%1000)) (T.replayed probe)
    check "new original transmission can restart sampling after replay"
        ((fst <$> T.acknowledged (host (9%1000)) fresh resumed) == Right (Just (seconds (2%1000))))

type Reference = (Int,[(Int,Integer,Double,Double,Double)])

native :: T.Config -> IO ()
native configuration = do
    records <- readFile "research/generated/roundtrip_reference_v1_20261105T041948NYC_ab87ad86f690.txt"
        >>= traverse (maybe (fail "invalid roundtrip fixture") pure . readMaybe)
            . filter (not . isPrefixOf "#") . lines
    check "native roundtrip corpus complete"
        (length records == 222 && sum (map (length . snd) records) == 898)
    errors <- traverse (compareNative configuration) records
    check "zero sentinel discrepancy is retained" (length [() | (1,e) <- zip (map fst records) errors, e > 1e-12] == 2)
    let agreement = maximum [e | (0,e) <- zip (map fst records) errors]
    putStrLn ("roundtrip native: 222 arithmetic sequences / 898 observations; nonzero max absolute seconds error=" ++ show agreement ++ "; two zero-sentinel witnesses differ explicitly")

compareNative :: T.Config -> Reference -> IO Double
compareNative configuration (zeroCase,observations) = do
    (_,maximumError) <- foldM step (T.start configuration,0) observations
    check "native numerical agreement on nonzero samples" (zeroCase == 1 || maximumError <= 1e-12)
    pure maximumError
  where
    step (state,worst) (operation,micros,nativeMean,nativeDeviation,nativeTimeout) = do
        next <- case operation of
            0 -> right (T.sample (seconds (micros%1000000)) state)
            1 -> pure (T.backoff state)
            _ -> fail "unknown roundtrip operation"
        let values = [maybe 0 (inSeconds . T.mean) (T.statistics next),
                maybe 0 (inSeconds . T.deviation) (T.statistics next),inSeconds (T.timeout next)]
            errors = zipWith (\exact actual -> abs (fromRational exact-actual)) values [nativeMean,nativeDeviation,nativeTimeout]
        pure (next,maximum (worst:errors))

sequences :: Int -> [a] -> [[a]]
sequences 0 _ = [[]]
sequences n xs = [x:rest | x <- xs, rest <- sequences (n-1) xs]
