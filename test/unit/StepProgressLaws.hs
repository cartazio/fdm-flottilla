-- Counter observations constrain execution prefixes, not scheduled timestamps.
-- Author: Carter Schonwald
module StepProgressLaws (run) where

import Control.Monad (foldM,forM_,unless)
import Data.List (find)
import Fleetholm.Clock qualified as C
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Motion.StepProgress qualified as Progress
import Fleetholm.Motion.Steps qualified as S

data Motor
data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

wordsOf :: Int -> [a] -> [[a]]
wordsOf 0 _ = [[]]
wordsOf n alphabet = [a:rest | a <- alphabet, rest <- wordsOf (n-1) alphabet]

chunks :: [(S.Direction,Int)] -> IO [K.Chunk Motor Device ()]
chunks runs = fst <$> foldM one ([],C.tick 0) runs
  where
    one (before,anchor) (direction,count) = do
        tolerance <- right (K.maxEarlyTicks 0)
        compiled <- right (K.compress K.LatestEnd tolerance anchor
            [P.request (C.tick (C.tickCount anchor+12000*toInteger i)) direction () | i <- [1..count]])
        case compiled of
            [chunk] -> pure (before ++ [chunk],K.lastTick anchor (K.command chunk))
            _ -> fail "a constant-interval test run must remain one record"

run :: IO ()
run = do
    let traces = concatMap (`wordsOf` [(S.Forward,1),(S.Forward,2),(S.Backward,1),(S.Backward,2)]) [0..4]
        sign S.Forward = 1
        sign S.Backward = -1
    forM_ traces $ \trace -> do
        compiled <- chunks trace
        forM_ [-20,0,80] $ \origin -> do
            let positions = scanl (+) origin (concatMap (\(d,n) -> replicate n (sign d)) trace)
                prefixes = zip [0..] positions
                firstPulses = map (+1) (take (length trace) (scanl (+) 0 (map (toInteger . snd) trace)))
                initial = foldl' (flip Progress.append) (Progress.start (S.stepIndex origin)) compiled
                oracle lower value = maybe (fail "actual execution prefix must be a candidate") (pure . fst)
                    (find (\(ordinal,position) -> ordinal >= lower && position == value) prefixes)
                validate lower actual value state = do
                    expected <- oracle lower value
                    check "progress is the earliest compatible expanded pulse prefix"
                        (Progress.minimumPulses state == expected && expected <= actual)
                    check "entered run credit is bounded by the earliest compatible first-pulse events"
                        (Progress.enteredRuns state == toInteger (length (takeWhile (<=expected) firstPulses)))
            forM_ prefixes $ \(i,firstPosition) -> do
                first <- right (Progress.observe (S.stepIndex firstPosition) initial)
                validate 0 i firstPosition first
                forM_ (drop (fromInteger i) prefixes) $ \(j,secondPosition) -> do
                    second <- right (Progress.observe (S.stepIndex secondPosition) first)
                    validate (Progress.minimumPulses first) j secondPosition second
            -- Observe every pulse, including revisits. This checks recurrence
            -- across the whole observation history of each generated trace,
            -- rather than restarting from the initial state after each pair.
            _ <- foldM (\state (i,value) -> do
                next <- right (Progress.observe (S.stepIndex value) state)
                validate (Progress.minimumPulses state) i value next
                check "observing every pulse resolves the exact execution prefix"
                    (Progress.minimumPulses next == i)
                pure next) initial prefixes
            pure ()
    compiled <- chunks [(S.Forward,2),(S.Backward,2),(S.Forward,2)]
    let initial = foldl' (flip Progress.append) (Progress.start (S.stepIndex 0)) compiled
    ambiguous <- right (Progress.observe (S.stepIndex 0) initial)
    check "returning to the initial index alone proves no pulse or record progress"
        (Progress.minimumPulses ambiguous == 0 && Progress.enteredRuns ambiguous == 0)
    first <- right (Progress.observe (S.stepIndex 2) ambiguous)
    second <- right (Progress.observe (S.stepIndex 0) first)
    third <- right (Progress.observe (S.stepIndex 2) second)
    check "ordered observations disambiguate repeated coordinates across reversals"
        (map Progress.minimumPulses [first,second,third] == [2,4,6]
            && map Progress.enteredRuns [first,second,third] == [1,2,3])
    check "an observation outside every remaining prefix is rejected"
        (case Progress.observe (S.stepIndex 3) third of Left (Progress.Unreachable _) -> True; _ -> False)
    case compiled of
        one:two:_ -> do
            partial <- right (Progress.observe (S.stepIndex 1) (Progress.append one (Progress.start (S.stepIndex 0))))
            check "unregistered continuation supplies no candidate"
                (case Progress.observe (S.stepIndex 0) partial of Left (Progress.Unreachable _) -> True; _ -> False)
            continued <- right (Progress.observe (S.stepIndex 0) (Progress.append two partial))
            check "appending preserves a partially consumed run and earlier credit"
                (Progress.minimumPulses continued == 4 && Progress.enteredRuns continued == 2)
        _ -> fail "missing continuation fixture"
    -- Exercise the firmware's largest run count without changing the physical
    -- step spacing. The oracle here is arithmetic, not a second implementation
    -- of the compressed-run traversal.
    large <- chunks [(S.Forward,65535),(S.Backward,65535)]
    let largeInitial = foldl' (flip Progress.append) (Progress.start (S.stepIndex 0)) large
    peak <- right (Progress.observe (S.stepIndex 65535) largeInitial)
    returned <- right (Progress.observe (S.stepIndex 0) peak)
    check "maximum-sized runs preserve pulse and run ordinals across reversal"
        (Progress.minimumPulses returned == 131070 && Progress.enteredRuns returned == 2)
    putStrLn "step progress: 341 run traces at three origins; ordered pairs and full histories match expanded-prefix and first-pulse oracles; reversal ambiguity, incremental registration and maximum-sized runs passed"
