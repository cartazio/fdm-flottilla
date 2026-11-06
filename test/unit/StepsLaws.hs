-- Author: Carter Schonwald
module StepsLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as S
import Control.Monad (foldM, forM_, unless)
import Data.List (isInfixOf, isPrefixOf, sortOn)
import Data.Ratio ((%))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data Motor

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    pitch <- right (S.pitch (millimetres (1/80)))
    let grid = S.grid pitch (millimetres 0) :: S.Grid Length Motor
    precision <- right (S.precision (seconds (1/1000000000000)))
    initial <- right (S.start grid (S.stepIndex 0) (C.printTime (seconds 0)) (millimetres 0))
    line <- right (S.phase (seconds (1/100)) (millimetresPerSecond 10) (millimetresPerSecondSquared 0))
    let (events, final) = S.advance precision line initial
    check "eight half-step crossings" (length events == 8 && S.index final == S.stepIndex 8)
    check "linear root brackets enclose exact times" (and
        [S.earliest event <= C.printTime (seconds ((fromIntegral n+1/2)/800))
            && S.latest event >= C.printTime (seconds ((fromIntegral n+1/2)/800))
        | (n,event) <- zip [0::Int ..] events])
    -- Peak is exactly half a step: touch then return, without crossing.
    tangent <- right (S.phase (seconds (1/100)) (millimetresPerSecond (5/2)) (millimetresPerSecondSquared (-500)))
    let (touches,returned) = S.advance precision tangent initial
    check "tangency does not step twice" (null touches && S.index returned == S.stepIndex 0)
    ties precision initial
    counts <- mapM analytic [(p,v,a,dt,offset) | p <- [1/80,1/160], v <- [-20,0,20]
                         , a <- [-1000,0,1000], dt <- [1/200,1/100,1/25], offset <- [-1/4,0,1/4]]
    putStrLn ("steps: " ++ show (length counts) ++ " phases and " ++ show (sum counts)
        ++ " analytic crossings; root certificates, subdivision, cell bounds and tangency passed")
    corpus <- readFile "research/generated/steps_reference_v1_20261105T015407NYC_4166acd1aebb.txt"
    fixtures <- mapM (maybe (fail "invalid native step fixture") pure . readMaybe)
        (filter (not . isPrefixOf "#") (lines corpus))
    (n,worst) <- foldM reference (0,0) (zip [0::Int ..] fixtures)
    putStrLn ("steps: " ++ show (length fixtures) ++ " actual native raw-crossing scenarios, " ++ show n
        ++ " crossing requests; maximum time discrepancy/seconds=" ++ show worst)
    boundaryDifferences
    (exit,_,errors) <- readProcessWithExitCode "ghc"
        ["-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference","test/compile-fail/StepActuatorCoercion.hs"] ""
    check "GHC rejects coercing step counts between actuators" (exit /= ExitSuccess
        && "Couldn't match type" `isInfixOf` errors && "FirstMotor" `isInfixOf` errors && "SecondMotor" `isInfixOf` errors)

ties :: S.Precision -> S.Cursor Length Motor -> IO ()
ties precision initial = do
    toBoundary <- right (S.phase (seconds (1/1600)) (millimetresPerSecond 10) (millimetresPerSecondSquared 0))
    still <- right (S.phase (seconds (1/100)) (millimetresPerSecond 0) (millimetresPerSecondSquared 0))
    onward <- right (S.phase (seconds (1/1000)) (millimetresPerSecond 1) (millimetresPerSecondSquared 0))
    let (first,atBoundary) = S.advance precision toBoundary initial
        (during,afterWait) = S.advance precision still atBoundary
        (last',afterCrossing) = S.advance precision onward afterWait
    check "exact endpoint and plateau retain cell" (null first && null during && S.index afterWait == S.stepIndex 0)
    check "departure from boundary emits exactly one at departure time" $ case last' of
        [event] -> S.earliest event == S.time afterWait && S.latest event == S.time afterWait
            && S.index afterCrossing == S.stepIndex 1
        _ -> False
    p <- right (S.pitch (millimetres (1/80)))
    check "initial cell mismatch is explicit" $ case S.start (S.grid p (millimetres 0) :: S.Grid Length Motor)
            (S.stepIndex 0) (C.printTime (seconds 0)) (millimetres (1/80)) of
        Left S.OutsideInitialCell -> True
        _ -> False
    check "zero pitch rejected" (S.pitch (millimetres 0) == Left S.NonPositivePitch)
    check "zero precision rejected" (S.precision (seconds 0) == Left S.NonPositivePrecision)

-- Independent root enumeration: solve the equation for every half-step plane,
-- using the quadratic formula rather than walking cells or bisecting roots.
-- Rational discriminants identify tangencies exactly; Double times are only
-- the independent comparison, with an explicit 1e-10 second tolerance.
analytic :: (Rational,Rational,Rational,Rational,Rational) -> IO Int
analytic (p,v,a,dt,offset) = do
    pitch <- right (S.pitch (millimetres p))
    precision <- right (S.precision (seconds (1/1000000000000)))
    let x0 = offset*p
        pos t = x0+v*t+a*t*t/2
        end = pos dt
        turn = -v/a
        extremes = [x0,end] ++ [pos turn | a /= 0, turn > 0, turn < dt]
        lowest = floor (minimum extremes/p)-1
        highest = ceiling (maximum extremes/p)+1
        roots :: Rational -> [Double]
        roots target
            | a == 0 = [fromRational ((target-x0)/v) | v /= 0]
            | discriminant <= 0 = []
            | otherwise = [(-fromRational v + sign*sqrt (fromRational discriminant))/fromRational a | sign <- [-1,1]]
          where discriminant = v*v-2*a*(x0-target)
        expected = sortOn fst
            [(t,if velocity > 0 then (S.Forward,k+1) else (S.Backward,k))
            | k <- [lowest..highest], let target = (fromInteger k+1/2)*p
            , t <- roots target, t >= 0, t < fromRational dt
            , not (target == end && abs (t-fromRational dt) < 1e-12)
            , let velocity = fromRational v+fromRational a*t, velocity /= 0]
    initial <- right (S.start (S.grid pitch (millimetres 0)) (S.stepIndex 0) (C.printTime (seconds 10)) (millimetres x0))
    whole <- right (S.phase (seconds dt) (millimetresPerSecond v) (millimetresPerSecondSquared a))
    first <- right (S.phase (seconds (dt/3)) (millimetresPerSecond v) (millimetresPerSecondSquared a))
    second <- right (S.phase (seconds (2*dt/3)) (millimetresPerSecond (v+a*dt/3)) (millimetresPerSecondSquared a))
    let (actual,final) = S.advance precision whole initial
        (left,middle) = S.advance precision first initial
        (right',final') = S.advance precision second middle
        split = left ++ right'
        signatures = map (\e -> (S.direction e,S.stepCount (S.destination e)))
    check ("analytic crossing count " ++ show (p,v,a,dt,offset,length actual,length expected)) (length actual == length expected)
    check "phase subdivision preserves crossing sequence and final cursor" (final == final' && signatures actual == signatures split)
    forM_ (zip actual split) $ \(one,two) ->
        check "subdivision root enclosures overlap" (S.earliest one <= S.latest two && S.earliest two <= S.latest one)
    forM_ (zip actual expected) $ \(event,(t,signature)) -> do
        let lo = inSeconds (C.elapsed (S.earliest event) (S.time initial))
            hi = inSeconds (C.elapsed (S.latest event) (S.time initial))
            target = inMillimetres (S.boundary event)
        check "root bracket width" (lo <= hi && hi-lo <= 1/1000000000000)
        check "exact polynomial root certificate" ((pos lo-target)*(pos hi-target) <= 0)
        check "analytic direction and destination" ((S.direction event,S.stepCount (S.destination event)) == signature)
        check "analytic time within tolerance" (fromRational lo-1e-10 <= t && t <= fromRational hi+1e-10)
    check "final position and cell containment" (S.position final == millimetres end
        && abs (inMillimetres (difference (S.position final) (S.commandedPosition final))) <= p/2)
    pure (length actual)

type Pair = (Integer,Integer)
type Reference = (Pair,Pair,[(Pair,Pair,Pair)],[(Int,Double)],Double)

fraction :: Pair -> Rational
fraction (n,d) = n%d

reference :: (Int,Double) -> (Int,Reference) -> IO (Int,Double)
reference (count,worst) (caseId,record@(_,_,_,expected,finalPosition)) = do
    (events,final) <- compileRecord record
    check ("native crossing count " ++ show caseId) (length events == length expected)
    errors <- traverse (\(event,(d,t)) -> do
        check ("native direction " ++ show caseId) (S.direction event == if d == 1 then S.Forward else S.Backward)
        let lo = fromRational (inSeconds (C.timeCoordinate (S.earliest event)))
            hi = fromRational (inSeconds (C.timeCoordinate (S.latest event)))
            err = max 0 (max (lo-t) (t-hi))
        check ("native root time " ++ show (caseId,t,lo,hi,err)) (err <= 1e-8)
        pure err) (zip events expected)
    check "native commanded position" (abs (fromRational (inMillimetres (S.commandedPosition final))-finalPosition) <= 1e-10)
    pure (count+length events,maximum (worst:errors))

compileRecord :: Reference -> IO ([S.Crossing Length Motor],S.Cursor Length Motor)
compileRecord (spacing,origin,inputs,_,_) = do
    pitch <- right (S.pitch (millimetres (fraction spacing)))
    precision <- right (S.precision (seconds (1/1000000000000)))
    initial <- right (S.start (S.grid pitch (millimetres (fraction origin)) :: S.Grid Length Motor)
        (S.stepIndex 0) (C.printTime (seconds 0)) (millimetres (fraction origin)))
    phases <- traverse (\(dt,v,a) -> right (S.phase (seconds (fraction dt))
        (millimetresPerSecond (fraction v)) (millimetresPerSecondSquared (fraction a)))) inputs
    let consume (accumulated,cursor) phase = let (next,cursor') = S.advance precision phase cursor in (accumulated++next,cursor')
    pure (foldl consume ([],initial) phases)

boundaryDifferences :: IO ()
boundaryDifferences = do
    corpus <- readFile "research/generated/steps_boundary_reference_v1_20261105T015407NYC_d2fe998d4959.txt"
    records <- mapM (maybe (fail "invalid native boundary fixture") pure . readMaybe)
        (filter (not . isPrefixOf "#") (lines corpus))
    compiled <- mapM compileRecord records
    let native = [events | (_,_,_,events,_) <- records]
    check "three explicit boundary-policy witnesses"
        (map length native == [1,2,1] && map (length . fst) compiled == [0,0,1])
    case (native,compiled) of
        ([[(1,endpoint)],[(1,up),(0,down)],[(1,early)]],[_,_,([event],_)]) -> do
            check "native endpoint emits at its boundary" (abs (endpoint-1/1600) < 1e-12)
            check "native tangent requests straddle the stationary point" (up < 0.005 && down > 0.005 && down-up < 0.000750)
            let departure = inSeconds (C.timeCoordinate (S.earliest event))
            check "candidate defers plateau crossing until departure" (departure == 17/1600
                && S.earliest event == S.latest event && abs (fromRational departure-early-0.01) < 1e-12)
            putStrLn ("steps: boundary alternatives retained: native/candidate counts [1,2,1]/[0,0,1]; native tangent request gap/seconds="
                ++ show (down-up) ++ "; plateau crossing deferred by 0.01 seconds")
        _ -> fail "unexpected boundary witness shape"
