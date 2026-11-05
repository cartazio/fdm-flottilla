-- Author: Carter Schonwald
module TrajectoryLaws (run) where

import Fleetholm.Mechanics
import Fleetholm.Reference.Braking qualified as B
import Fleetholm.Motion.Trajectory qualified as T
import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Data.List (isPrefixOf, sort)
import Data.Ratio ((%))
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

close :: Double -> Double -> Bool
close x y = abs (x-y) <= 1e-11 * max 1 (max (abs x) (abs y))

make :: Rational -> Rational -> Rational -> Rational -> Rational -> IO T.Plan
make d u w cap a = T.plan <$> right (T.request (millimetres d)
    (squareSpeed (millimetresPerSecond u)) (squareSpeed (millimetresPerSecond w))
    (squareSpeed (millimetresPerSecond cap)) (millimetresPerSecondSquared a))

referenceCase :: ([(Integer,Integer)], [Double]) -> IO ()
referenceCase (input,expected) = do
    check "fixture denominators are positive" (all ((> 0) . snd) input)
    case (map (uncurry (%)) input,expected) of
        ([d,u,w,cap,a], [ta,tc,td,refU,refPeak,refW]) -> do
            shape <- make d u w cap a
            profile <- right (T.timePlan shape)
            let lengths = T.phaseLengths shape
                peak = T.peakSquared shape
                actualTimes = map inSeconds (toList (T.phaseDurations profile))
                expectedTimes = [ta,tc,td]
            check "exact phase lengths partition the requested distance"
                (sum (map inMillimetres (toList lengths)) == d && all (>= millimetres 0) lengths)
            check "peak meets endpoint and limit constraints"
                (peak >= squareSpeed (millimetresPerSecond u)
                    && peak >= squareSpeed (millimetresPerSecond w)
                    && peak <= squareSpeed (millimetresPerSecond cap))
            check ("actual upstream durations; input=" ++ show input
                    ++ "; expected=" ++ show expectedTimes ++ "; actual=" ++ show actualTimes)
                (and (zipWith close actualTimes expectedTimes))
            check "actual upstream velocities"
                (and (zipWith close [fromRational u, sqrt (fromRational (inSquareMillimetresPerSquareSecond peak)), fromRational w]
                    [refU,refPeak,refW]))
            let T.Parts upTime coastTime _ = T.phaseDurations profile
                end = inSeconds (T.totalTime profile)
                times = sort $ [seconds (end * fraction) | fraction <- [0,0.01,0.25,0.5,0.75,0.99,1]]
                    ++ [upTime,add upTime coastTime,T.totalTime profile]
            observations <- traverse (\time -> case (T.sample profile time, T.samplePhases profile time) of
                (Just x, Just y) -> do
                    check "direct evaluator agrees with emitted phase evaluator"
                        (close (inMillimetres (T.pathDistance x)) (inMillimetres (T.pathDistance y))
                            && close (inMillimetresPerSecond (T.pathSpeed x)) (inMillimetresPerSecond (T.pathSpeed y)))
                    let travelled = inMillimetres (T.pathDistance x)
                        speed = inMillimetresPerSecond (T.pathSpeed x)
                    check "sample lies within physical path and speed bounds"
                        (travelled >= -1e-10 && travelled <= fromRational d + 1e-10
                            && speed >= -1e-10 && speed <= fromRational cap + 1e-10)
                    pure x
                _ -> fail ("missing in-domain sample: " ++ show (inSeconds time,end))) times
            check "path distance is monotone"
                (and (zipWith (\x y -> inMillimetres (T.pathDistance x) <= inMillimetres (T.pathDistance y) + 1e-10)
                    observations (drop 1 observations)))
            let phases = T.phases profile
                phaseDistance p = acceleratedDistance (T.phaseStartSpeed p) (T.phaseAcceleration p) (T.phaseDuration p)
            check "integrating emitted phases reconstructs distance without endpoint snapping"
                (close (sum (map (inMillimetres . phaseDistance) phases)) (fromRational d))
            case reverse phases of
                final:_ -> check "final phase velocity reaches the endpoint without snapping"
                    (close (inMillimetresPerSecond (advanceSpeed (T.phaseStartSpeed final)
                        (T.phaseAcceleration final) (T.phaseDuration final))) (fromRational w))
                [] -> fail "positive-length profile has no phases"
            forM_ (zip phases (drop 1 phases)) $ \(p,q) -> do
                check "phase time continuity"
                    (add (T.phaseStartTime p) (T.phaseDuration p) == T.phaseStartTime q)
                check "phase position continuity"
                    (close (inMillimetres (add (T.phaseStartDistance p) (phaseDistance p)))
                        (inMillimetres (T.phaseStartDistance q)))
                check "phase speed continuity"
                    (close (inMillimetresPerSecond (advanceSpeed (T.phaseStartSpeed p) (T.phaseAcceleration p) (T.phaseDuration p)))
                        (inMillimetresPerSecond (T.phaseStartSpeed q)))
        _ -> fail "malformed upstream trajectory fixture"

run :: IO ()
run = do
    content <- readFile "research/generated/trajectory_reference_v1_20261104T232044NYC_8d528a6cebf0.txt"
    let rows = filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content)
    records <- traverse (maybe (fail "cannot parse trajectory fixture") pure . readMaybe) rows
    check "reference corpus contains all expected cases" (length records == 381)
    mapM_ referenceCase records
    triangular <- make 10 0 0 100 100
    check "triangular exact distance partition"
        (T.phaseLengths triangular == T.Parts (millimetres 5) (millimetres 0) (millimetres 5))
    check "triangular exact squared peak"
        (T.peakSquared triangular == brakingBudget (millimetresPerSecondSquared 100) (millimetres 5))
    trapezoidal <- make 20 0 0 10 10
    check "trapezoidal exact distance partition"
        (T.phaseLengths trapezoidal == T.Parts (millimetres 5) (millimetres 10) (millimetres 5))
    timed <- right (T.timePlan trapezoidal)
    check "phase durations" (T.phaseDurations timed == T.Parts (seconds 1) (seconds 1) (seconds 1))
    check "endpoints are part of the sampled domain"
        (T.sample timed (seconds 0) == Just (T.Sample (millimetres 0) (millimetresPerSecond 0))
         && T.sample timed (seconds 3) == Just (T.Sample (millimetres 20) (millimetresPerSecond 0)))
    check "sampling outside the local-time domain is explicit"
        (all ((== Nothing) . T.sample timed . seconds) [-1,4,0/0,1/0])
    forM_ [triangular,trapezoidal] $ \shape -> do
        profile <- right (T.timePlan shape)
        let end = inSeconds (T.totalTime profile)
        forM_ [0..100 :: Int] $ \i -> do
            let t = seconds (end * fromIntegral i / 100)
            case (T.sample profile t, T.samplePhases profile t) of
                (Just (T.Sample d v), Just (T.Sample d' v')) ->
                    check "direct and phase-list denotations agree"
                        (close (inMillimetres d) (inMillimetres d')
                            && close (inMillimetresPerSecond v) (inMillimetresPerSecond v'))
                _ -> fail "missing in-domain sample"
    pureCruise <- make 10 5 5 5 100
    cruise <- right (T.timePlan pureCruise)
    check "zero-duration ramps are absent from phase sequence" (length (T.phases cruise) == 1)
    accelOnly <- make (1%2) 0 10 10 100
    decelOnly <- make (1%2) 10 0 10 100
    forM_ [accelOnly,decelOnly] $ \shape -> do
        profile <- right (T.timePlan shape)
        check "one-sided ramp has one phase" (length (T.phases profile) == 1)
    check "independent malformed fields accumulate"
        (case T.request (millimetres (-1)) (scale (-1) (squareSpeed (millimetresPerSecond 1)))
                (scale (-2) (squareSpeed (millimetresPerSecond 1)))
                (squareSpeed (millimetresPerSecond 0)) (millimetresPerSecondSquared 0) of
            Left problems -> length problems == 5
            Right _ -> False)
    check "unreachable endpoint speeds rejected before phase construction"
        (case T.request (millimetres 1) (squareSpeed (millimetresPerSecond 0)) (squareSpeed (millimetresPerSecond 100))
                (squareSpeed (millimetresPerSecond 100)) (millimetresPerSecondSquared 100) of
            Left problems -> elem T.UnreachableEndpoints problems
            Right _ -> False)
    let segmentLength = millimetres (1%1000)
        acceleration = millimetresPerSecondSquared 100
        cap = millimetresPerSecond 100
    braking <- maybe (fail "braking segment") pure (B.segment cap acceleration segmentLength)
    boundary <- maybe (fail "braking terminal") pure (B.boundary (millimetresPerSecond 0))
    let entryBound = B.boundarySquared (B.step braking boundary)
    fromBraking <- T.plan <$> right (T.request segmentLength entryBound (B.boundarySquared boundary)
        (squareSpeed cap) acceleration)
    check "braking bounds feed exact trajectory without taking a rational square root"
        (T.phaseLengths fromBraking == T.Parts (millimetres 0) (millimetres 0) segmentLength)
    _ <- right (T.timePlan fromBraking)
    putStrLn "trajectory: exact distance partitions, typed phase timing, dual evaluation, and domain validation passed"
    putStrLn "trajectory: 381 actual upstream timing fixtures; phase integrals, continuity and sampled path/speed bounds passed"
