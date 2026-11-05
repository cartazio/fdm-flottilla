-- Author: Carter Schonwald
module EnvelopeLaws (run) where

import Fleetholm.Motion.Envelope qualified as E
import Fleetholm.Mechanics
import Fleetholm.Motion.Trajectory qualified as T
import Fleetholm.Motion.Window qualified as W
import Control.Monad (foldM, forM_, unless)
import Data.List (groupBy, isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

sq :: Rational -> Quantity SquaredSpeed Rational
sq = squareMillimetresPerSquareSecond

segment :: Rational -> Rational -> Rational -> IO E.Segment
segment budget entry exit = right (E.segment (millimetres (budget/2))
    (millimetresPerSecondSquared 1) (sq entry) (sq (max 1 (max entry exit))) (sq exit))

type Record = (Int,Int,Bool,[[Double]],[[Double]],[Int])
type Observation = ([Double],W.Choice [Double])

choices :: Record -> IO [Observation]
choices (_,_,lazy,rows,_,_) = do
    let item row = case take 8 row of
            [_,_,_,u,p,b,c,cb] -> do
                constraints <- right (W.constraints (W.Spec (q u) (q p) (q b) (q c) (q cb)))
                pure (row,constraints)
            _ -> fail "malformed envelope input fixture"
        q = squareMillimetresPerSquareSecond
    input <- traverse item rows
    selected <- right (W.select (if lazy then W.Lazy else W.Drain) input)
    pure [(W.payload choice,choice) | choice <- W.released selected]

exactBound :: Quantity SquaredSpeed Double -> Quantity SquaredSpeed Rational
exactBound = sq . toRational . inSquareMillimetresPerSquareSecond

fromObservation :: Observation -> IO E.Segment
fromObservation (row,choice) = case row of
    _:d:a:_ -> right (E.segment (millimetres (toRational d))
        (millimetresPerSecondSquared (toRational a)) (exactBound (W.entrySquared choice))
        (exactBound (W.peakSquared choice)) (exactBound (W.exitSquared choice)))
    _ -> fail "malformed trajectory observation"

-- Total moves, changed moves, maximum squared-speed reduction and its
-- equivalent local stopping distance, with an exact witness.
data Stats = Stats Int Int Rational Rational (Maybe ([Double],E.Reductions))

scenario :: Stats -> [Record] -> IO Stats
scenario stats records = do
    observations <- concat <$> traverse choices records
    input <- traverse fromObservation observations >>= maybe (fail "empty reference scenario") pure . NE.nonEmpty
    envelope <- right (E.reconcile (E.Anchors (Just (sq 0)) (Just (sq 0))) input)
    let output = NE.toList (E.resolved envelope)
    check "reconciliation preserves the complete path size" (length observations == length output)
    check "shared boundary speeds agree exactly" $
        and (zipWith (==) (map E.exitSquared output) (drop 1 (map E.entrySquared output)))
    againInput <- traverse (\((row,_),resolution) -> case row of
        _:d:a:_ -> right (E.segment (millimetres (toRational d))
            (millimetresPerSecondSquared (toRational a)) (E.entrySquared resolution)
            (T.peakSquared (E.trajectory resolution)) (E.exitSquared resolution))
        _ -> fail "malformed idempotence input") (zip observations output)
        >>= maybe (fail "empty idempotence path") pure . NE.nonEmpty
    again <- right (E.reconcile (E.Anchors (Just (sq 0)) (Just (sq 0))) againInput)
    check "whole-path reconciliation is idempotent"
        (E.boundaries again == E.boundaries envelope && all (\r -> E.reductions r == E.Reductions (sq 0) (sq 0) (sq 0)) (E.resolved again))
    foldM observe stats (zip observations output)
  where
    observe (Stats count changed worstSquared worstDistance witness) ((row,_),resolution) = case row of
        _:d:a:_ -> do
            let r = E.reductions resolution
                deltas = map inSquareMillimetresPerSquareSecond [E.entryReduction r,E.peakReduction r,E.exitReduction r]
                largest = maximum deltas
                equivalent = largest/(2*toRational a)
                lengths = T.phaseLengths (E.trajectory resolution)
            check "reconciliation only lowers proposed speeds" (all (>= 0) deltas)
            check "reconciled exact phases partition original distance"
                (all (>= millimetres 0) lengths && foldr add (millimetres 0) lengths == millimetres (toRational d))
            timed <- right (T.timePlan (E.trajectory resolution))
            check "reconciled durations are nonnegative" (all (>= seconds 0) (T.phaseDurations timed))
            case reverse (T.phases timed) of
                [] -> fail "nonempty reconciled path has no timed phases"
                finalPhase:_ -> do
                    let integratedDistance = add (T.phaseStartDistance finalPhase)
                            (acceleratedDistance (T.phaseStartSpeed finalPhase) (T.phaseAcceleration finalPhase) (T.phaseDuration finalPhase))
                        integratedSpeed = advanceSpeed (T.phaseStartSpeed finalPhase)
                            (T.phaseAcceleration finalPhase) (T.phaseDuration finalPhase)
                        expectedSpeed = sqrt (fromRational (inSquareMillimetresPerSquareSecond (E.exitSquared resolution)))
                        near x y = abs (x-y) <= 1e-11 * maximum [1,abs x,abs y]
                    check "timed final phase integrates to the original length without endpoint pinning"
                        (near (inMillimetres integratedDistance) d)
                    check "timed final phase integrates to the shared exit speed"
                        (near (inMillimetresPerSecond integratedSpeed) expectedSpeed)
            pure (Stats (count+1) (changed + if largest > 0 then 1 else 0)
                (max worstSquared largest) (max worstDistance equivalent)
                (if equivalent > worstDistance then Just (row,r) else witness))
        _ -> fail "malformed correction observation"

run :: IO ()
run = do
    forM_ [(a,b,c,d,x,y,z) | a <- [0,1,3],b <- [0,1,3],c <- [0,1,3],d <- [0,1,3],x <- [1,2],y <- [1,2],z <- [1,2]] $
        \(a,b,c,d,x,y,z) -> do
            s <- sequence [segment x a b,segment y b c,segment z c d]
            input <- maybe (fail "empty path") pure (NE.nonEmpty s)
            envelope <- right (E.reconcile (E.Anchors Nothing Nothing) input)
            let actual = map inSquareMillimetresPerSquareSecond (NE.toList (E.boundaries envelope))
                candidates = [[p,q,r,t] | p <- [0..a],q <- [0..b],r <- [0..c],t <- [0..d],
                    abs (p-q) <= x,abs (q-r) <= y,abs (r-t) <= z]
                greatest = foldr (zipWith max) [0,0,0,0] candidates
            check "two sweeps give the greatest feasible boundary vector" (actual == greatest)
            forM_ (E.resolved envelope) $ \resolution -> do
                let lengths = T.phaseLengths (E.trajectory resolution)
                check "every reconciled trajectory has nonnegative phases" (all (>= millimetres 0) lengths)
                _ <- right (T.timePlan (E.trajectory resolution))
                pure ()
    first <- segment 1 3 0
    check "committed entry cannot silently decrease" $
        case E.reconcile (E.Anchors (Just (sq 3)) Nothing) (first :| []) of
            Left errors -> elem E.CommittedEntryInfeasible errors
            Right _ -> False
    accepted <- right (E.reconcile (E.Anchors (Just (sq 1)) (Just (sq 0))) (first :| []))
    check "feasible committed endpoints are exact" (E.boundaries accepted == sq 1 :| [sq 0])
    reverseFirst <- segment 1 0 3
    check "committed exit cannot silently decrease" $
        case E.reconcile (E.Anchors Nothing (Just (sq 3))) (reverseFirst :| []) of
            Left errors -> elem E.CommittedExitInfeasible errors
            Right _ -> False
    check "independent malformed endpoint anchors accumulate" $
        case E.reconcile (E.Anchors (Just (sq (-1))) (Just (sq (-2)))) (first :| []) of
            Left errors -> length errors == 2
            Right _ -> False
    left <- segment 10 0 3
    rightSegment <- segment 10 1 0
    shared <- right (E.reconcile (E.Anchors Nothing Nothing) (left :| [rightSegment]))
    check "disagreeing adjacent proposals intersect at the shared boundary"
        (E.boundaries shared == sq 0 :| [sq 1,sq 0])
    content <- readFile "research/generated/lookahead_reference_v1_20261104T232913NYC_11bca9e2567a.txt"
    records <- traverse (maybe (fail "cannot parse envelope fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "envelope consumes the complete lookahead fixture" (length records == 2688)
    let groups = groupBy (\(a,_,_,_,_,_) (b,_,_,_,_,_) -> a == b) records
    check "envelope corpus has 120 whole paths" (length groups == 120)
    Stats count changed worstSquared worstDistance witness <- foldM scenario (Stats 0 0 0 0 Nothing) groups
    check "all selected moves lower, including the strict-contract witnesses" (count == 3708 && changed > 0)
    putStrLn "envelope: greatest feasible boundaries against exhaustive integer oracle; fixed-boundary rejection and exact phase feasibility passed"
    putStrLn ("envelope: 120 complete paths / " ++ show count ++ " trajectories lower; changed=" ++ show changed)
    putStrLn ("envelope: maximum squared-speed reduction/mm2_s2=" ++ show (fromRational worstSquared :: Double)
        ++ "; maximum equivalent local stopping-distance reduction/mm=" ++ show (fromRational worstDistance :: Double))
    putStrLn ("envelope: exact worst stopping-distance reduction=" ++ show worstDistance ++ "; witness=" ++ show witness)
    mixedContent <- readFile "research/generated/motion_reference_v1_20261105T000342NYC_cbdbfa10a2b3.txt"
    mixed <- traverse (maybe (fail "cannot parse mixed envelope fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines mixedContent))
    let mixedGroups = groupBy (\(a,_,_,_,_,_) (b,_,_,_,_,_) -> a == b) mixed
    check "mixed envelope corpus complete" (length mixed == 396 && length mixedGroups == 18)
    Stats mixedCount mixedChanged mixedSquared mixedDistance _ <- foldM scenario (Stats 0 0 0 0 Nothing) mixedGroups
    check "all mixed-motion paths lower through reconciliation" (mixedCount == 540)
    putStrLn ("envelope: 18 mixed paths / " ++ show mixedCount ++ " trajectories lower; changed=" ++ show mixedChanged
        ++ "; maximum squared-speed reduction=" ++ show (fromRational mixedSquared :: Double)
        ++ "; maximum equivalent stopping-distance reduction/mm=" ++ show (fromRational mixedDistance :: Double))
