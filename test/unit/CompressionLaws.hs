-- Author: Carter Schonwald
module CompressionLaws (run) where
import Fleetholm.Clock qualified as C
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Mechanics
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Motion.Steps qualified as S
import Control.Monad (foldM, forM_, unless, when)
import Data.List (isPrefixOf, maximumBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Ord (comparing)
import Text.Read (readMaybe)

data Device
data Motor
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    rankChecks
    tolerance <- right (K.maxEarlyTicks 0)
    let inputs = [P.request (C.tick t) S.Forward () :: P.Request Motor Device () | t <- [1000,2001,3003,4006]]
    chunks <- right (K.compress K.LatestEnd tolerance (C.tick 0) inputs)
    check "exact quadratic tick sequence is one command" (length chunks == 1)
    case chunks of
        [chunk] -> do
            check "arithmetic progression parameters" (K.intervalTicks (K.command chunk) == 1000
                && K.pulseCount (K.command chunk) == 4 && K.incrementTicks (K.command chunk) == 1)
            check "decoded output exactly matches zero-error requests"
                (NE.toList (K.expand (K.anchor chunk) (K.command chunk)) == map P.atTick inputs)
        _ -> fail "one compression chunk required"
    forM_ [K.LatestEnd,K.SmallestIncrement] $ \choice ->
        forM_ [(gaps,allowance) | gaps <- sequence (replicate 4 [2,3,5]), allowance <- [0,1,2]] $ \(gaps,allowance) ->
            exhaustive choice gaps allowance
    limits
    pipeline
    corpus <- readFile "research/generated/compression_reference_v1_20261105T022018NYC_2eb4a8876afa.txt"
    fixtures <- traverse (maybe (fail "invalid native compression fixture") pure . readMaybe)
        (filter (not . isPrefixOf "#") (lines corpus))
    (native,latest,smallest,better) <- foldM reference (0,0,0,0) (zip [0::Int ..] fixtures)
    check "native compression corpus complete" (length fixtures == 45 && native == 504)
    putStrLn "compression: 486 exhaustive integer-search cases; decoded timing bounds, direction boundaries, 65535-count splitting and provenance passed"
    putStrLn ("compression: 45 native scenarios / 7200 requests; native/latest-end/smallest-increment run counts="
        ++ show (native,latest,smallest) ++ "; native suffixes with a strictly longer feasible prefix=" ++ show better)

-- Independent oracle: integrate successive intervals, rather than invert the
-- candidate's quadratic offset. Include both sides of every pulse boundary.
rankChecks :: IO ()
rankChecks = do
    forM_ [(epoch,interval,count,increment) | epoch <- [0,4294966296], interval <- [120,1200,12000],
            count <- [1,2,8,32], increment <- [-3,0,3]] $ \(epoch,interval,count,increment) -> do
        command <- right (K.run interval count increment :: Either (NonEmpty K.CommandProblem) (K.Run Device))
        let ticks = drop 1 (scanl (+) epoch [interval+toInteger i*increment | i <- [0..count-1]])
            queries = epoch-1 : epoch : concat [[tick-1,tick,tick+1] | tick <- ticks]
        forM_ queries $ \query -> check "compressed rank equals independently accumulated pulse prefixes"
            (K.countThrough (C.tick epoch) command (C.tick query) == length (takeWhile (<=query) ticks))
    -- Protocol count boundary, not an engineering travel/precision example.
    longest <- right (K.run 120 65535 0 :: Either (NonEmpty K.CommandProblem) (K.Run Device))
    forM_ [0,1,65534,65535] $ \count ->
        check "rank covers the full command count without expanding it"
            (K.countThrough (C.tick 0) longest (C.tick (120*toInteger count)) == count)

pipeline :: IO ()
pipeline = do
    pitch <- right (S.pitch (millimetres (1/80)))
    precision <- right (S.precision (seconds (1/1000000000000)))
    start <- right (S.start (S.grid pitch (millimetres 0) :: S.Grid Length Motor) (S.stepIndex 0)
        (C.printTime (seconds 0)) (millimetres 0))
    phase <- right (S.phase (seconds (1/100)) (millimetresPerSecond 10) (millimetresPerSecondSquared 0))
    rate <- right (C.rate 12000000 :: Either C.Problem (C.Rate Device))
    let clock = C.clock (C.printTime (seconds 0)) (C.tickPosition 0) rate
        (crossings,_) = S.advance precision phase start
    quantized <- traverse (right . P.quantize P.NearestTiesUp clock) crossings
    (selected,_) <- foldM (\(out,buffer) pulse -> do
        (decisions,next) <- right (P.append pulse buffer)
        pure (out ++ [p | P.Released p <- decisions],next)) ([],P.empty P.keepAll) quantized
    tolerance <- right (K.maxEarlyTicks 0)
    chunks <- right (K.compress K.SmallestIncrement tolerance (C.tick 0) selected)
    check "actuator-to-command pipeline retains source crossings"
        (map P.payload (concatMap (NE.toList . K.requests) chunks) == crossings)
    check "actuator-to-command pipeline preserves all eight pulse times"
        (map C.tickCount (concatMap (\c -> NE.toList (K.expand (K.anchor c) (K.command c))) chunks)
            == [7500,22500..112500])

-- Independent exhaustive enumeration of first interval and increment. Decode
-- by repeated interval addition, not the candidate's triangular closed form.
exhaustive :: K.Choice -> [Integer] -> Integer -> IO ()
exhaustive choice gaps allowance = do
    let times = drop 1 (scanl (+) 0 gaps)
        bounds = zipWith (\gap t -> (t-min allowance (gap `div` 2),t)) gaps times
        largest = sum gaps
        firstUpper = case times of t:_ -> t; [] -> 0
        candidates = [(n,i,a) | n <- [1..length times], i <- [1..firstUpper]
            , a <- if n == 1 then [0] else [-largest..largest]
            , let intervals = [i+fromIntegral k*a | k <- [0..n-1]], all (>0) intervals
            , let emitted = drop 1 (scanl (+) 0 intervals)
            , and (zipWith (\t (lo,hi) -> lo <= t && t <= hi) emitted bounds)]
        score (n,i,a) = let end = fromIntegral n*i+fromIntegral (n*(n-1))*a `div` 2 in
            (n,case choice of K.LatestEnd -> (end,i,negate (abs a)); K.SmallestIncrement -> (negate (abs a),end,i))
    expected <- case candidates of [] -> fail "oracle expected a feasible first interval"; _ -> pure (maximumBy (comparing score) candidates)
    windows <- traverse (\(lo,hi) -> right (K.window (C.tick lo) (C.tick hi))) bounds >>= nonempty
    actual <- right (K.fitPrefix choice (C.tick 0 :: C.Tick Device) windows)
    check ("exact search disagrees with exhaustive oracle " ++ show (choice,gaps,allowance,expected,actual))
        ((K.pulseCount actual,K.intervalTicks actual,K.incrementTicks actual) == expected)

nonempty :: [a] -> IO (NonEmpty a)
nonempty = maybe (fail "expected nonempty input") pure . NE.nonEmpty

limits :: IO ()
limits = do
    check "independent command fields accumulate faults" $
        (K.run 0 0 40000 :: Either (NonEmpty K.CommandProblem) (K.Run Device))
            == Left (K.CountOutsideRange :| [K.IncrementOutsideRange,K.IntervalOutsideRange])
    check "negative final interval rejected" $ case K.run 10 3 (-6) :: Either (NonEmpty K.CommandProblem) (K.Run Device) of
        Left _ -> True
        _ -> False
    zero <- right (K.maxEarlyTicks 0)
    let pulses = [P.request (C.tick (i*1000)) S.Forward i :: P.Request Motor Device Integer | i <- [1..65536]]
    chunks <- right (K.compress K.LatestEnd zero (C.tick 0) pulses)
    check "count limit splits without lost requests" (map (K.pulseCount . K.command) chunks == [65535,1]
        && concatMap (NE.toList . K.requests) chunks == pulses)
    let mixed = [P.request (C.tick (i*1000)) d i :: P.Request Motor Device Integer
                | (i,d) <- zip [1..] [S.Forward,S.Forward,S.Backward,S.Backward]]
    switched <- right (K.compress K.SmallestIncrement zero (C.tick 0) mixed)
    check "direction changes split commands" (map K.direction switched == [S.Forward,S.Backward]
        && map (K.pulseCount . K.command) switched == [2,2])
    check "duplicate request ticks are diagnosed" $ case K.compress K.LatestEnd zero (C.tick 0) (take 1 mixed ++ mixed) of
        Left _ -> True
        _ -> False

type NativeRun = (Integer,Integer,Int,Integer)
type Reference = (Integer,Integer,[Integer],[NativeRun])
type Stats = (Int,Int,Int,Int)

reference :: Stats -> (Int,Reference) -> IO Stats
reference (nr,lr,sr,better) (caseId,(initial,allowance,times,nativeRuns)) = do
    check "native scenario has 160 requested pulses" (length times == 160)
    tolerance <- right (K.maxEarlyTicks allowance)
    let pulses = [P.request (C.tick t) S.Forward t :: P.Request Motor Device Integer | t <- times]
    latest <- right (K.compress K.LatestEnd tolerance (C.tick initial) pulses)
    smallest <- right (K.compress K.SmallestIncrement tolerance (C.tick initial) pulses)
    forM_ [latest,smallest] $ \chunks -> do
        check "whole-stream request provenance" (concatMap (NE.toList . K.requests) chunks == pulses)
        _ <- foldM (\previous chunk -> do
            check "command anchors compose through emitted endpoints" (K.anchor chunk == previous)
            pure (K.lastTick previous (K.command chunk))) (C.tick initial) chunks
        forM_ chunks $ \chunk -> do
            let emitted = map C.tickCount (NE.toList (K.expand (K.anchor chunk) (K.command chunk)))
                requested = map (C.tickCount . P.atTick) (NE.toList (K.requests chunk))
            verify allowance (C.tickCount (K.anchor chunk)) requested emitted
            check "chunk count matches source and bounds" (K.pulseCount (K.command chunk) == length requested
                && length (K.timingWindows chunk) == length requested)
    (_,remaining,more) <- foldM (native tolerance) (initial,times,0) nativeRuns
    check "native commands cover entire requested stream" (null remaining)
    when (length nativeRuns /= length smallest || length nativeRuns /= length latest) $
        putStrLn ("compression witness: scenario=" ++ show caseId ++ "; native/latest/smallest runs="
            ++ show (length nativeRuns,length latest,length smallest))
    pure (nr+length nativeRuns,lr+length latest,sr+length smallest,better+more)
  where
    native tolerance (previous,remaining,more) (start,i,n,a) = do
        check "native command anchors compose" (start == previous)
        command <- right (K.run i n a :: Either (NonEmpty K.CommandProblem) (K.Run Device))
        verify allowance start (take n remaining) (map C.tickCount (NE.toList (K.expand (C.tick start) command)))
        nonemptyTimes <- nonempty (map C.tick remaining)
        bounds <- right (K.earlyWindows tolerance (C.tick start) nonemptyTimes)
        exact <- right (K.fitPrefix K.LatestEnd (C.tick start) bounds)
        check "exact search covers at least native heuristic prefix" (K.pulseCount exact >= n)
        pure (C.tickCount (K.lastTick (C.tick start) command),drop n remaining,more + if K.pulseCount exact > n then 1 else 0)

-- Independently recompute timing bounds from requested gaps and actual run
-- anchors. Do not trust the candidate's attached window as its own verifier.
verify :: Integer -> Integer -> [Integer] -> [Integer] -> IO ()
verify allowance initial requested emitted = do
    check "run cardinality" (length requested == length emitted)
    check "emitted ticks strictly increase" (and (zipWith (<) (initial:emitted) emitted))
    forM_ (zip3 (initial:requested) requested emitted) $ \(previous,wanted,actual) ->
        check "decoded pulse lies inside independent early-time allowance"
            (actual <= wanted && wanted-actual <= min allowance ((wanted-previous) `div` 2))
