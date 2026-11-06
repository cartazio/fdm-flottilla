-- Author: Carter Schonwald
module ClockTrackingLaws (run) where

import Control.Monad (forM_, unless)
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.ClockObservation qualified as O
import Fleetholm.Runtime.ClockBounds qualified as Constant
import Fleetholm.Runtime.ClockTracking qualified as T

data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds
observation :: Rational -> Rational -> Rational -> Rational -> IO (O.Observation Device)
observation s e lo hi = right (O.observation (host s) (host e) (C.tickPosition lo) (C.tickPosition hi))
rates :: Rational -> Rational -> IO (O.RateBand Device)
rates lo hi = do
    low <- right (C.rate lo)
    high <- right (C.rate hi)
    right (O.rateBand low high)

run :: IO ()
run = do
    band <- rates 1 3
    -- Normalized arithmetic oracle, not a physical oscillator profile.
    -- Enumerate piecewise-linear trajectories independently of the update rule.
    let cases = [(lo,hi,gap,width,l,u) | (lo,hi) <- [(0,0),(0,2),(2,3)]
            , gap <- [0..2],width <- [0..2],l <- [-1..16],u <- [l,l+1]]
    forM_ cases $ \(lo,hi,gap,width,l,u) -> do
        initial <- observation 0 0 (fromIntegral lo) (fromIntegral hi)
        sample <- observation (fromIntegral gap) (fromIntegral (gap+width)) (fromIntegral l) (fromIntegral u)
        let accepted = [last path | path <- paths (gap+width) [lo..hi],crosses l u (drop gap path)]
            actual = T.refine sample (T.begin band initial)
        case (accepted,actual) of
            ([],Left (T.Inconsistent _ _)) -> pure ()
            (_:_,Right state) -> do
                projected <- right (T.predict state (host (fromIntegral (gap+width))))
                check "tracking agrees with exhaustive trajectory endpoints"
                    (O.lower projected == C.tickPosition (fromIntegral (minimum accepted))
                        && O.upper projected == C.tickPosition (fromIntegral (maximum accepted)))
            _ -> fail "tracking disagrees with independent trajectory feasibility"
    physicalTrace
    epochCases
    counterPassage
    initial <- observation 0 1 0 1
    overlap <- observation (1/2) 2 1 3
    let state = T.begin band initial
    check "overlap requires history rather than pretending independence"
        (case T.refine overlap state of Left (T.Overlapping _ _) -> True; _ -> False)
    check "forward tracker refuses retrospective projection"
        (case T.predict state (host 0) of Left (T.BeforeAnchor _ _) -> True; _ -> False)
    putStrLn ("clock tracking: " ++ show (length cases) ++ " exhaustive trajectory cases; counter-passage duality, varying 12 MHz rate, overlap, conflicts and epoch ambiguity passed")
  where
    paths :: Int -> [Integer] -> [[Integer]]
    paths count starts = [scanl (+) start increments | start <- starts,increments <- sequences count]
    sequences 0 = [[]]
    sequences n = [rate:rest | rate <- [1..3],rest <- sequences (n-1)]
    crosses lo hi [point] = lo <= point && point <= hi
    crosses lo hi points = any (\(a,b) -> a <= hi && lo <= b) (zip points (drop 1 points))

physicalTrace :: IO ()
physicalTrace = do
    band <- rates 11998800 12001200 -- Explicit +/-100 ppm model, not measured hardware.
    a <- observation 100 100 720000000 720000000
    b <- observation 101 101 731999700 731999700
    c <- observation 102 102 744000000 744000000
    first <- right (T.refine b (T.begin band a))
    second <- right (T.refine c first)
    projected <- right (T.predict second (host 103))
    check "varying-rate model permits a rate change and retains future uncertainty"
        (O.lower projected == C.tickPosition 755998800 && O.upper projected == C.tickPosition 756001200)
    fixed <- right (Constant.refine b (Constant.begin band a))
    check "constant and varying-rate models have different explicit assumptions"
        (case Constant.refine c fixed of Left _ -> True; _ -> False)
    bad <- observation 103 103 760000000 760000000
    check "contradiction retains prior tracking state and rejected observation"
        (T.refine bad second == Left (T.Inconsistent second bad))

-- Inverse/forward law: the conservative passage time has arrived exactly when
-- every reachable integer counter is past the target. Exercise fractional
-- bounds, varying rates and epochs on both sides of a low-word wrap.
counterPassage :: IO ()
counterPassage = forM_ [(1000000,1000000),(11998800,12001200)] $ \(slow,fast) -> do
    band <- rates slow fast
    forM_ [0,4294967290,8589934592 :: Integer] $ \origin ->
        forM_ [0,1/2,3/2] $ \fraction -> do
            sample <- observation 100 100 (fromInteger origin+fraction) (fromInteger origin+fraction+2)
            let state = T.begin band sample
            forM_ [-1,0,1,1200000] $ \offset -> do
                let target = C.tick (origin+offset)
                    passage = T.pastTick state target
                forM_ [host 100,host (100+1/1000000),host (100+1/10),host 101,passage] $ \at -> do
                    possible <- right (T.predict state at)
                    check "counter passage is dual to the forward lower reachable bound"
                        ((passage <= at) == (C.floorTick (O.lower possible) > target))

epochCases :: IO ()
epochCases = do
    band <- rates 12000000 12000000
    let modulus = 4294967296
    a <- observation 100 100 (modulus-12) (modulus-12)
    let initial = T.begin band a
    wrapped <- right (T.counter (host (100+1/1000000)) (host (100+1/1000000)) (C.wireTick 0) initial)
    atWrap <- right (T.predict wrapped (host (100+1/1000000)))
    check "unique wrapped counter is lifted using the reachable range"
        (O.lower atWrap == C.tickPosition modulus && O.upper atWrap == C.tickPosition modulus)
    check "counter outside the reachable window cannot silently reset the tracker"
        (case T.counter (host (100+1/1000000)) (host (100+1/1000000)) (C.wireTick 1000) initial of
            Left (T.CounterResolution _ _ C.NoCandidate) -> True; _ -> False)
    check "long bracket reports ambiguity rather than choosing the nearest epoch"
        (case T.counter (host 100) (host 1000) (C.wireTick 0) initial of
            Left (T.CounterResolution _ _ (C.Ambiguous _ _)) -> True; _ -> False)
