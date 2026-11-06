-- Author: Carter Schonwald
module PolynomialStepsLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as S
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE

data Extruder
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    spacing <- right (S.pitch (millimetres (1/80)))
    tolerance <- right (S.precision (seconds (1/1000000000)))
    let grid = S.grid spacing (millimetres 0) :: S.Grid Length Extruder
        origin = C.printTime (seconds 10)
        signature = map (\e -> (S.direction e,S.destination e))
    -- Differential check against the existing independent quadratic algorithm.
    forM_ [(v,a,dt) | v <- [-20,0,20], a <- [-1000,0,1000], dt <- [1/200,1/100,1/25]] $ \(v,a,dt) -> do
        cursor <- right (S.start grid (S.stepIndex 0) origin (millimetres 0))
        quadratic <- right (S.phase (seconds dt) (millimetresPerSecond v) (millimetresPerSecondSquared a))
        polynomial <- right (S.polynomialPhase (seconds dt) (millimetres 0 :| map millimetres [v*dt,a*dt*dt/2]))
        let (expected,end) = S.advance tolerance quadratic cursor
        (actual,end') <- right (S.advancePolynomial tolerance polynomial cursor)
        check "polynomial and quadratic crossings have identical direction/index sequence and cursor" (signature actual == signature expected && end == end')
        forM_ (zip actual expected) $ \(x,y) -> check "independent exact time brackets overlap"
            (S.earliest x <= S.latest y && S.earliest y <= S.latest x)
    cursor <- right (S.start grid (S.stepIndex 0) origin (millimetres 0))
    let runPhase values = do
            p <- right (S.polynomialPhase (seconds (1/100)) (fmap millimetres values))
            right (S.advancePolynomial tolerance p cursor)
    -- x = halfPitch * (1 - (2u-1)^4): fourth-order tangent at u=1/2.
    (touches,_) <- runPhase (0 :| [1/20,-3/20,1/5,-1/10])
    check "quartic tangent emits no pair of invented steps" (null touches)
    -- x = halfPitch + (u-1/2)^3 / 20: stationary, odd-order crossing.
    (crosses,_) <- runPhase (0 :| [3/80,-3/40,1/20])
    check "stationary cubic crossing emits once at its exact time" (case crosses of
        [event] -> S.direction event == S.Forward && S.earliest event == C.after (seconds (1/200)) origin && S.latest event == S.earliest event
        _ -> False)
    discontinuous <- right (S.polynomialPhase (seconds 1) (millimetres 1 :| []))
    check "absolute polynomial must join the cursor" (case S.advancePolynomial tolerance discontinuous cursor of Left S.DiscontinuousPosition -> True; _ -> False)
    forM_ [-1,1] $ \sign -> do
        let boundary = millimetres (sign/160)
        arrive <- right (S.polynomialPhase (seconds (1/100)) (millimetres 0 :| [boundary]))
        plateau <- right (S.polynomialPhase (seconds (1/100)) (boundary :| []))
        depart <- right (S.polynomialPhase (seconds (1/100)) (boundary :| [millimetres (sign/1000)]))
        (before,atBoundary) <- right (S.advancePolynomial tolerance arrive cursor)
        (during,afterWait) <- right (S.advancePolynomial tolerance plateau atBoundary)
        (after,afterDeparture) <- right (S.advancePolynomial tolerance depart afterWait)
        check "polynomial endpoint ties and plateaus retain the cell in both directions" (null before && null during && S.index afterWait == S.stepIndex 0)
        check "polynomial departure emits once at the exact start time" (case after of
            [event] -> S.earliest event == S.time afterWait && S.latest event == S.time afterWait
                && S.index afterDeparture == S.stepIndex (if sign > 0 then 1 else -1)
            _ -> False)
    let quartics = [0 :| [a,b,c,d] | a <- [-1/20,0,1/20], b <- [-1/10,0,1/10], c <- [-1/5,1/5], d <- [-1/10,1/10]]
        transform offset factor cs = NE.fromList
            [sum [value * fromInteger (choose i k) * offset^(i-k) * factor^k
                | (i,value) <- zip [0..] (NE.toList cs), i >= k] | k <- [0..NE.length cs-1]]
        choose n k = product [toInteger (n-k+1)..toInteger n] `div` product [1..toInteger k]
    forM_ quartics $ \cs -> do
        whole <- right (S.polynomialPhase (seconds (1/100)) (millimetres <$> cs))
        left <- right (S.polynomialPhase (seconds (1/300)) (millimetres <$> transform 0 (1/3) cs))
        rightPhase <- right (S.polynomialPhase (seconds (1/150)) (millimetres <$> transform (1/3) (2/3) cs))
        (events,final) <- right (S.advancePolynomial tolerance whole cursor)
        (first,middle) <- right (S.advancePolynomial tolerance left cursor)
        (last',final') <- right (S.advancePolynomial tolerance rightPhase middle)
        check "quartic subdivision preserves crossing sequence and final cursor" (signature events == signature (first++last') && final == final')
        check "quartic final cell contains physical position"
            (abs (inMillimetres (difference (S.position final) (S.commandedPosition final))) <= 1/160)
        forM_ events $ \event -> do
            let at instant = foldr (\c rest -> c+u*rest) 0 cs
                  where u = inSeconds (C.elapsed instant origin)*100
                lo = at (S.earliest event)-inMillimetres (S.boundary event)
                hi = at (S.latest event)-inMillimetres (S.boundary event)
            check "quartic enclosure has the declared crossing orientation" (case S.direction event of
                S.Forward -> lo <= 0 && hi >= 0
                S.Backward -> lo >= 0 && hi <= 0)
        forM_ (zip events (first++last')) $ \(x,y) -> check "quartic subdivision enclosures overlap"
            (S.earliest x <= S.latest y && S.earliest y <= S.latest x)
    putStrLn ("polynomial steps: quadratic differential corpus, " ++ show (length quartics) ++ " quartic subdivisions and oriented enclosures, fourth-order tangent, stationary cubic crossing, endpoint/plateau departure and continuity admission passed")
