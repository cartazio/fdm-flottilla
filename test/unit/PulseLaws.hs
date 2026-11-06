-- Author: Carter Schonwald
module PulseLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Motion.Steps qualified as S
import Control.Monad (foldM, forM_, unless)
import Data.List (isPrefixOf, sortOn)
import Text.Read (readMaybe)

data Motor
data Device

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

request :: Integer -> S.Direction -> P.Request Motor Device Integer
request n d = P.request (C.tick n) d n

run :: IO ()
run = do
    rate <- right (C.rate 16000000)
    policy <- right (P.cancelWithin rate (seconds (3/4000)))
    let empty = P.empty policy
        first = request 16000000 S.Forward
        reverse' = request 16011999 S.Backward
    (a,pending) <- right (P.append first empty)
    (b,cancelled) <- right (P.append reverse' pending)
    check "opposite pair below threshold cancels with provenance"
        (null a && b == [P.Cancelled first reverse'] && P.pending cancelled == Nothing)
    let (release,committed) = P.commitPending pending
    (c,kept) <- right (P.append reverse' committed)
    let (finish,_) = P.commitPending kept
    check "committed requests cannot be retroactively cancelled"
        (release == [P.Released first] && null c && finish == [P.Released reverse'])
    check "ordering survives cancellation" $ case P.append (request 16011998 S.Forward) cancelled of
        Left (P.NonIncreasingTicks _ _) -> True
        _ -> False
    check "colliding ticks are explicit" $ case P.append reverse' cancelled of
        Left (P.NonIncreasingTicks _ _) -> True
        _ -> False
    let (early,unchanged) = P.releaseThrough (C.tick 15999999) pending
        (due,cleared) = P.releaseThrough (C.tick 16000000) pending
    check "release deadline is inclusive" (null early && unchanged == pending && due == [P.Released first] && P.pending cleared == Nothing)
    check "commit is idempotent" (P.commitPending cleared == ([],cleared))
    (zero,zeroState) <- right (P.append (request 0 S.Forward) (P.empty P.keepAll))
    check "tick zero is a coordinate, not an absent sentinel" (zero == [P.Released (request 0 S.Forward)] && P.pending zeroState == Nothing)
    (_,zeroPending) <- right (P.append (request 0 S.Forward) empty)
    (zeroCancel,_) <- right (P.append (request 1 S.Backward) zeroPending)
    check "pending tick zero participates in cancellation"
        (zeroCancel == [P.Cancelled (request 0 S.Forward) (request 1 S.Backward)])
    quantization
    corpus <- readFile "research/generated/pulse_reference_v1_20261105T020641NYC_360d4beaf605.txt"
    fixtures <- traverse (maybe (fail "invalid native pulse fixture") pure . readMaybe)
        (filter (not . isPrefixOf "#") (lines corpus))
    counts <- traverse reference fixtures
    check "pulse corpus coverage" (length fixtures == 441 && sum (map fst counts) == 2916)
    putStrLn ("pulse: 441 native scenarios / 2916 append-commit-flush transitions; selected pulses and pending state agree; cancellation pairs="
        ++ show (sum (map snd counts)))
    putStrLn "pulse: provenance partition, net displacement, keep-all identity, quantization ambiguity and commitment laws passed"

quantization :: IO ()
quantization = do
    pitch <- right (S.pitch (millimetres (1/80)))
    fine <- right (S.precision (seconds (1/1000000000000)))
    coarse <- right (S.precision (seconds (1/100)))
    initial <- right (S.start (S.grid pitch (millimetres 0) :: S.Grid Length Motor) (S.stepIndex 0)
        (C.printTime (seconds 0)) (millimetres 0))
    phase <- right (S.phase (seconds (1/100)) (millimetresPerSecond 10) (millimetresPerSecondSquared 0))
    accelerated <- right (S.phase (seconds (1/100)) (millimetresPerSecond 10) (millimetresPerSecondSquared 1))
    rate <- right (C.rate 12000000 :: Either C.Problem (C.Rate Device))
    let clock = C.clock (C.printTime (seconds 0)) (C.tickPosition 0) rate
        (crossings,_) = S.advance fine phase initial
        (uncertain,_) = S.advance coarse accelerated initial
    pulses <- traverse (right . P.quantize P.Floor clock) crossings
    check "steps to clocked requests retain actuator and source payload"
        (map (C.tickCount . P.atTick) pulses == [7500,22500..112500]
            && map P.payload pulses == crossings)
    finePitch <- right (S.pitch (millimetres (1/400)))
    fastClock <- right (C.rate 1000000 :: Either C.Problem (C.Rate Device))
    forM_ [20,-20] $ \velocity -> do
        start <- right (S.start (S.grid finePitch (millimetres 0) :: S.Grid Length Motor) (S.stepIndex 0)
            (C.printTime (seconds 0)) (millimetres 0))
        cruise <- right (S.phase (seconds (1/1000)) (millimetresPerSecond velocity) (millimetresPerSecondSquared 0))
        let (linear,_) = S.advance coarse cruise start
            device = C.clock (C.printTime (seconds 0)) (C.tickPosition 0) fastClock
        check "constant-velocity crossings are points even with coarse requested precision"
            (length linear == 8 && all (\event -> S.earliest event == S.latest event) linear)
        rounded <- traverse (right . P.quantize P.NearestTiesUp device) linear
        check "constant-velocity half-ticks obey the declared tie rule in either direction"
            (map (C.tickCount . P.atTick) rounded == [63,188..938])
    check "coarse crossing enclosure preserves tick ambiguity" $ case uncertain of
        first:_ -> case P.quantize P.Floor clock first of
            Left (P.AmbiguousTicks lo hi) -> lo < hi
            _ -> False
        _ -> False
    first <- case crossings of event:_ -> pure event; [] -> fail "nonempty integration trace required"
    forM_ [(0,7500,7500,7500),(-1/2,7499,7500,7500),(-15001/2,-1,0,0)] $ \(anchor,floorExpected,ceilExpected,nearestExpected) -> do
        let shifted = C.clock (C.printTime (seconds 0)) (C.tickPosition anchor) rate
        forM_ [(P.Floor,floorExpected),(P.Ceiling,ceilExpected),(P.NearestTiesUp,nearestExpected)] $ \(rounding,expected) -> do
            pulse <- right (P.quantize rounding shifted first)
            check "explicit rounding and signed epoch ties" (C.tickCount (P.atTick pulse) == expected)

type Action = (Int,Integer,Int)
type Snapshot = (Integer,Int,[(Integer,Int)])
type Reference = (Integer,[(Action,Snapshot)])
type Request = P.Request Motor Device Integer
type Buffer = P.Buffer Motor Device Integer
type Decision = P.Decision Motor Device Integer

apply :: Action -> Buffer -> IO ([Decision],Buffer)
apply (op,tick,dir) buffer = case op of
    0 -> right (P.append (request tick (if dir == 1 then S.Forward else S.Backward)) buffer)
    1 -> pure (P.commitPending buffer)
    2 -> pure (P.releaseThrough (C.tick tick) buffer)
    _ -> fail "unknown native action"

signed :: Request -> Integer
signed pulse = case P.direction pulse of S.Forward -> 1; S.Backward -> -1

observe :: Request -> (Integer,Int)
observe pulse = (C.tickCount (P.atTick pulse),if P.direction pulse == S.Forward then 1 else 0)

reference :: Reference -> IO (Int,Int)
reference (frequency,observations) = do
    rate <- right (C.rate (fromInteger frequency))
    policy <- right (P.cancelWithin rate (seconds (3/4000)))
    (_,_,_,_,cancelled) <- foldM step (P.empty policy,[],[],[],0) observations
    (_,kept) <- foldM keep (P.empty P.keepAll,[]) (map fst observations)
    let inputs = [request t (if d == 1 then S.Forward else S.Backward) | ((0,t,d),_) <- observations]
    check "keep-all releases the input stream unchanged" (kept == inputs)
    pure (length observations,cancelled)
  where
    keep (buffer,output) action = do
        (decisions,next) <- apply action buffer
        check "keep-all never cancels or retains a request" (all isReleased decisions && P.pending next == Nothing)
        pure (next,output ++ [pulse | P.Released pulse <- decisions])
    isReleased (P.Released _) = True
    isReleased _ = False
    step (buffer,inputs,output,discarded,count) (action@(op,tick,dir),(pendingTick,pendingDir,expected)) = do
        (decisions,next) <- apply action buffer
        let released = output ++ [pulse | P.Released pulse <- decisions]
            pairs = [(a,b) | P.Cancelled a b <- decisions]
            removed = discarded ++ concatMap (\(a,b) -> [a,b]) pairs
            allInputs = inputs ++ [request tick (if dir == 1 then S.Forward else S.Backward) | op == 0]
            held = maybe [] pure (P.pending next)
            expectedPending = if pendingTick == 0 then Nothing else Just (pendingTick,pendingDir)
        check "native released pulse sequence" (map observe released == expected)
        check "native pending pulse" (fmap observe (P.pending next) == expectedPending)
        check "every input has exactly one provenance outcome"
            (sortOn P.atTick (released ++ removed ++ held) == allInputs)
        check "cancellation preserves net commanded displacement"
            (sum (map signed allInputs) == sum (map signed (released ++ held)))
        forM_ pairs $ \(a,b) -> check "cancellation witness has opposite directions within strict window"
            (P.direction a /= P.direction b
                && fromInteger (C.tickCount (P.atTick b)-C.tickCount (P.atTick a)) < (fromInteger frequency*3/4000 :: Rational))
        pure (next,allInputs,released,removed,count+length pairs)
