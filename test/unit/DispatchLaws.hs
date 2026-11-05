-- Author: Carter Schonwald
module DispatchLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as B
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Runtime.Dispatch qualified as S
import Fleetholm.Mechanics
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))

data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds
coordinate :: C.Instant C.Host -> Rational
coordinate = inSeconds . C.timeCoordinate

run :: IO ()
run = do
    forM_ [(lo,hi,dt,width) | (lo,hi) <- [(1,1),(1,2),(2,3)], dt <- [0,1/2], width <- [0,1]] $ \shape ->
        forM_ [(a,a+w) | a <- [-2,0,2,4], w <- [0,1,3]] $ \target ->
            forM_ [(0,0),(0,1/4),(1/4,1/2)] $ \delay ->
                forM_ [S.ContinuousCoordinate,S.FloorCounter] (exhaustive shape target delay)
    boundaries
    physical
    putStrLn "dispatch: 864 clock/delay/target interpretations checked against direct forward evaluation at critical boundaries and interiors; latency algebra and 12 MHz case passed"

-- This oracle uses the known half-plane rectangle/trapezoid of a single
-- observation directly, not candidate inverse projections. Critical sends
-- partition the real line into regions with constant constraint truth values.
-- Include interpolated clocks as well as the vertices.
exhaustive :: (Rational,Rational,Rational,Rational) -> (Integer,Integer) -> (Rational,Rational) -> S.Meaning -> IO ()
exhaustive (rlo,rhi,dt,width) (lo,hi) (dl,dh) meaning = do
    low <- right (C.rate rlo)
    high <- right (C.rate rhi)
    band <- right (B.rateBand low high)
    observation <- right (B.observation (host 0) (host dt) (C.tickPosition 0) (C.tickPosition width))
    target <- right (D.window (C.tick lo) (C.tick hi) :: Either D.Problem (D.Window Device))
    delays <- right (S.latency (seconds dl) (seconds dh))
    let clocks = [(r,(-r*dt)*(1-weight)+width*weight) | r <- [rlo,(rlo+rhi)/2,rhi], weight <- [0,1/3,1]]
        end = fromInteger hi + case meaning of S.ContinuousCoordinate -> 0; S.FloorCounter -> 1
        critical = sort (nub (concat [[(fromInteger lo-b)/r-dl,(end-b)/r-dh] | (r,b) <- clocks]))
        samples = nub (critical ++ [x-1 | x <- critical] ++ [x+1 | x <- critical]
            ++ zipWith (\a b -> (a+b)/2) critical (drop 1 critical))
        allowed send = all (\(r,b,d) ->
            let value = b+r*(send+d)
            in case meaning of
                S.ContinuousCoordinate -> value >= fromInteger lo && value <= fromInteger hi
                S.FloorCounter -> let count = floor value :: Integer in count >= lo && count <= hi)
            [(r,b,d) | (r,b) <- clocks, d <- [dl,(dl+dh)/2,dh]]
        result = S.dispatch meaning (B.begin band observation) delays target
    forM_ samples $ \send -> check "inverse send membership equals forward universal constraints"
        (either (const False) (S.contains (host send)) result == allowed send)
    case result of
        Left _ -> check "infeasible interval has no critical/interior witness" (not (any allowed samples))
        Right w -> do
            check "earliest allowed send is included" (allowed (coordinate (S.earliest w)))
            check "upper endpoint interpretation retained"
                (S.upperBoundary w == case meaning of S.ContinuousCoordinate -> S.Inclusive; S.FloorCounter -> S.Exclusive)
            forM_ samples $ \available -> case S.notBefore (host available) w of
                Left _ -> check "clamp empties only after permitted endpoint"
                    (host available > S.latest w || host available == S.latest w && S.upperBoundary w == S.Exclusive)
                Right clipped -> forM_ samples $ \send ->
                    check "host availability is an intersection"
                        (S.contains (host send) clipped == (send >= available && S.contains (host send) w))

boundaries :: IO ()
boundaries = do
    check "independent invalid latency errors accumulate"
        (S.latency (seconds 0) (seconds (-1)) == Left (S.NegativeLatency :| [S.ReversedLatency]))
    intervals <- traverse (\(a,b) -> right (S.latency (seconds a) (seconds b))) [(0,0),(0,1/1000),(1/1000,1/500)]
    forM_ intervals $ \a -> do
        check "latency identity" (a <> mempty == a && mempty <> a == a)
        forM_ intervals $ \b -> do
            check "sequential bounds add" (S.minimumLatency (a <> b) == add (S.minimumLatency a) (S.minimumLatency b)
                && S.maximumLatency (a <> b) == add (S.maximumLatency a) (S.maximumLatency b))
            forM_ intervals $ \c -> check "latency associativity" ((a <> b) <> c == a <> (b <> c))
    rate <- right (C.rate 12000000)
    band <- right (B.rateBand rate rate)
    observation <- right (B.observation (host 100) (host 100) (C.tickPosition 720000000) (C.tickPosition 720000000))
    target <- right (D.window (C.tick 720012000) (C.tick 720012000) :: Either D.Problem (D.Window Device))
    let envelope = B.begin band observation
    closed <- right (S.dispatch S.ContinuousCoordinate envelope mempty target)
    check "exact continuous arrival has a singleton send window"
        (S.earliest closed == host (100+1/1000) && S.latest closed == S.earliest closed && S.contains (S.latest closed) closed)
    counter <- right (S.dispatch S.FloorCounter envelope mempty target)
    check "one counter value denotes a half-open tick cell"
        (S.earliest counter == S.earliest closed && S.latest counter == host (100+12001/12000000)
            && not (S.contains (S.latest counter) counter))
    check "exclusive endpoint cannot be selected by availability clamp" (isLeft (S.notBefore (S.latest counter) counter))
    uncertain <- right (S.latency (seconds 0) (seconds (1/1000000)))
    check "uncertain latency cannot guarantee an exact continuous instant"
        (isLeft (S.dispatch S.ContinuousCoordinate envelope uncertain target))

physical :: IO ()
physical = do
    low <- right (C.rate 11999880)
    high <- right (C.rate 12000120)
    band <- right (B.rateBand low high)
    first <- right (B.observation (host 100) (host 100) (C.tickPosition 720000000) (C.tickPosition 720000001))
    let envelope = B.begin band first
    target <- right (D.window (C.tick 720060000) (C.tick 720120000) :: Either D.Problem (D.Window Device))
    delays <- right (S.latency (seconds (1/2000)) (seconds (1/1000)))
    w <- right (S.dispatch S.ContinuousCoordinate envelope delays target)
    check "12 MHz, 10 ppm and 0.5-1 ms delay have exact rational bounds"
        (S.earliest w == host (100+60000/11999880-1/2000)
            && S.latest w == host (100+119999/12000120-1/1000))
    forM_ [S.earliest w,S.latest w] $ \send -> do
        let earliestArrival = B.lower (B.predict envelope (C.after (S.minimumLatency delays) send))
            latestArrival = B.upper (B.predict envelope (C.after (S.maximumLatency delays) send))
        check "guarantee checked by separate forward prediction"
            (C.tickCoordinate earliestArrival >= 720060000 && C.tickCoordinate latestArrival <= 720120000)
    second <- right (B.observation (host (100+1/100)) (host (100+1/100)) (C.tickPosition 720120000) (C.tickPosition 720120000))
    refined <- right (B.refine second envelope)
    improved <- right (S.dispatch S.ContinuousCoordinate refined delays target)
    check "more clock evidence only expands allowed sends"
        (S.earliest improved <= S.earliest w && S.latest improved >= S.latest w)
    wider <- right (S.latency (seconds 0) (seconds (1/500)))
    restricted <- right (S.dispatch S.ContinuousCoordinate envelope wider target)
    check "more latency uncertainty only contracts allowed sends"
        (S.earliest restricted >= S.earliest w && S.latest restricted <= S.latest w)
