-- Author: Carter Schonwald
module ClockBoundsLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as B
import Fleetholm.Mechanics
import Control.Monad (foldM, forM_, unless)
import Data.List (inits, tails)
import Data.List.NonEmpty qualified as NE

data Device

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    low <- right (C.rate 11998800 :: Either C.Problem (C.Rate Device))
    high <- right (C.rate 12001200)
    band <- right (B.rateBand low high)
    first <- right (B.counterObservation (C.hostTime (seconds 100)) (C.hostTime (seconds (100+1/1000))) (C.tick 720000000))
    let envelope = B.begin band first
        predicted = B.predict envelope (C.hostTime (seconds 100))
    check "initial observation bounds the anchor"
        (C.tickCoordinate (B.lower predicted) == 720000000-12001200/1000
            && C.tickCoordinate (B.upper predicted) == 720000001)
    second <- right (B.counterObservation (C.hostTime (seconds 101)) (C.hostTime (seconds (101+1/1000))) (C.tick 732000000))
    refined <- right (B.refine second envelope)
    let old = B.predict envelope (C.hostTime (seconds 102))
        new = B.predict refined (C.hostTime (seconds 102))
    check "additional evidence only narrows predictions" (B.lower new >= B.lower old && B.upper new <= B.upper old)
    impossible <- right (B.counterObservation (C.hostTime (seconds 101)) (C.hostTime (seconds (101+1/1000))) (C.tick 800000000))
    check "inconsistent observation is explicit" $ case B.refine impossible refined of
        Left conflict -> B.rejected conflict == impossible && length (B.prior conflict) == 2
            && B.assumedRates conflict == band
        Right _ -> False
    check "independent observation errors accumulate" $
        B.observation (host 2) (host 1) (C.tickPosition 2 :: C.TickPosition Device) (C.tickPosition 1)
            == Left (B.ReversedTimes NE.:| [B.ReversedReading])
    check "reversed rate band" (B.rateBand high low == Left B.ReversedRates)
    degenerate
    counts <- mapM scenario [(drift,width) | drift <- [-25,0,25], width <- [1/2000,1/1000,1/250]]
    putStrLn ("clock bounds: " ++ show (sum counts) ++ " independent vertex-oracle projections and inverse projections; narrowing, order, degeneracy and conflict provenance passed")

host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

point :: Rational -> Rational -> IO (B.Observation Device)
point t k = right (B.observation (host t) (host t) (C.tickPosition k) (C.tickPosition k))

degenerate :: IO ()
degenerate = do
    lo <- right (C.rate 11998800)
    hi <- right (C.rate 12001200)
    band <- right (B.rateBand lo hi)
    a <- point 100 720000000
    b <- point 101 732000000
    singleton <- right (B.refine b (B.begin band a))
    let projected = B.predict singleton (host 103)
    check "line collapses to unique affine clock" (B.lower projected == C.tickPosition 756000000 && B.upper projected == B.lower projected)
    same <- right (B.refine a singleton)
    check "point remains after redundant clipping" (B.predict same (host 103) == projected)
    bad <- point 102 744000001
    check "incompatible point empties region" (case B.refine bad singleton of Left _ -> True; _ -> False)
    rate <- right (C.rate 12000000)
    fixed <- right (B.rateBand rate rate)
    fixedPoint <- right (B.refine b (B.begin fixed a))
    check "fixed-rate point initialization" (B.predict fixedPoint (host 103) == projected)
    bracket <- right (B.counterObservation (host 100) (host (100+1/1000)) (C.tick 720000000))
    line <- right (B.refine a (B.begin fixed bracket))
    check "fixed-rate segment contracts to point" (B.predict line (host 103) == projected)
    range <- right (C.tickRange (C.floorTick (B.lower projected)) (C.floorTick (B.upper projected)))
    check "bounded projection feeds counter lifting" (C.resolve range (C.lowWord (C.tick 756000000)) == C.Unique (C.tick 756000000))

-- This oracle does not clip polygons. Enumerate all pairs of boundary lines,
-- solve their 2x2 systems and retain points satisfying every inequality.
-- Coordinates: (ticks/second, ticks at host time zero). Constraint a*r+b*x<=c.
type Constraint = (Rational,Rational,Rational)

constraints :: Rational -> Rational -> [B.Observation Device] -> [Constraint]
constraints rlo rhi observations = (-1,0,-rlo):(1,0,rhi):concatMap cuts observations
  where
    cuts o = [(inSeconds (C.timeCoordinate (B.earliest o)),1,C.tickCoordinate (B.upper (B.reading o)))
             ,(-inSeconds (C.timeCoordinate (B.latest o)),-1,-C.tickCoordinate (B.lower (B.reading o)))]

oracle :: [Constraint] -> Rational -> Maybe (Rational,Rational)
oracle cs t = case values of
    [] -> Nothing
    _ -> Just (minimum values,maximum values)
  where
    values = [r*t+x | (r,x) <- vertices cs]

vertices :: [Constraint] -> [(Rational,Rational)]
vertices cs = [(r,x) | (a,b,c):rest <- tails cs, (d,e,f) <- rest
                    , let det = a*e-b*d, det /= 0
                    , let r = (c*e-b*f)/det, let x = (a*f-c*d)/det
                    , all (\(g,h,j) -> g*r+h*x <= j) cs]

scenario :: (Rational,Rational) -> IO Int
scenario (drift,width) = do
    let rlo = 11998800
        rhi = 12001200
        trueRate = 12000000*(1+drift/1000000)
        trueClock t = 720000000 + trueRate*(t-100)
        times = [100..110]
        queries = [99,100,100+1/3,105,112]
    lo <- right (C.rate rlo)
    hi <- right (C.rate rhi)
    band <- right (B.rateBand lo hi)
    observations <- mapM (\t -> right (B.counterObservation (host (t-width/3)) (host (t+2*width/3)) (C.tick (floor (trueClock t))))) times
    forM_ [prefix | prefix@(_:_) <- inits observations] $ \prefix -> do
        envelope <- assemble band prefix
        backwards <- assemble band (reverse prefix)
        duplicate <- right (foldM (flip B.refine) envelope prefix)
        forM_ queries $ \t -> do
            let bounds = B.predict envelope (host t)
                actual = (C.tickCoordinate (B.lower bounds),C.tickCoordinate (B.upper bounds))
            check "polygon agrees with independent constraint intersections" (Just actual == oracle (constraints rlo rhi prefix) t)
            check "true clock remains enclosed" (fst actual <= trueClock t && trueClock t <= snd actual)
            check "observation order preserves denotation" (B.predict backwards (host t) == bounds)
            check "repeated evidence preserves denotation" (B.predict duplicate (host t) == bounds)
            let target = trueClock t
                inverse = B.timeAt envelope (C.tickPosition target)
                inverseValues = [(target-x)/r | (r,x) <- vertices (constraints rlo rhi prefix)]
            case inverseValues of
                [] -> fail "independent inverse oracle unexpectedly empty"
                _ -> check "inverse agrees with independent constraint intersections"
                    (B.earliestTime inverse == host (minimum inverseValues) && B.latestTime inverse == host (maximum inverseValues))
            check "actual crossing remains enclosed" (B.earliestTime inverse <= host t && host t <= B.latestTime inverse)
            check "inverse independent of observation order" (B.timeAt backwards (C.tickPosition target) == inverse)
    -- A conflicting reading after physically modest elapsed time must also
    -- give an empty independent feasible set, rather than evict old evidence.
    envelope <- assemble band observations
    bad <- point 111 (trueClock 111 + 100000)
    check "oracle agrees about inconsistent evidence" (oracle (constraints rlo rhi (observations ++ [bad])) 111 == Nothing)
    check "candidate retains inconsistent evidence" (case B.refine bad envelope of Left _ -> True; _ -> False)
    pure (length observations * length queries)
assemble :: B.RateBand Device -> [B.Observation Device] -> IO (B.Envelope Device)
assemble _ [] = fail "test requires nonempty observation sequence"
assemble band (o:os) = right (foldM (flip B.refine) (B.begin band o) os)
