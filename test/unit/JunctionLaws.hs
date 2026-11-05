-- Author: Carter Schonwald
module JunctionLaws (run) where

import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Mechanics
import Fleetholm.Motion.Window qualified as W
import Control.Monad (foldM, unless)
import Data.List (isPrefixOf)
import Text.Read (readMaybe)

type Record = (Int,Int,Bool,[[Double]],[[Double]],[Int])

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

close :: Double -> Double -> Bool
close x y = abs (x-y) <= 1e-11 * max 1 (max (abs x) (abs y))

make :: J.Vector3 Double -> Double -> Double -> Double -> Double -> IO J.Segment
make displacement speed acceleration deviation cruise = right $ J.segment $
    J.Spec (millimetres <$> displacement) (millimetresPerSecond speed)
        (millimetresPerSecondSquared acceleration) (millimetres deviation) cruise

checkGeometry :: (Int,J.Joined) -> [Double] -> IO ()
checkGeometry (tag,joined) row = case row of
    [referenceTag,d,_,entry,peak,budget,cruiseEntry,cruiseBudget,_,_,_,_,_,_,_] -> do
        let spec = W.inspectConstraints (J.constraintsOf joined)
            actual = map inSquareMillimetresPerSquareSecond
                [W.entryLimit spec,W.peakLimit spec,W.accelerationBudget spec,W.cruiseEntryLimit spec,W.cruiseBudget spec]
        check "Haskell geometry independently reconstructs all upstream bounds"
            (tag == round referenceTag && close (inMillimetres (J.segmentLength (J.segmentOf joined))) d
                && and (zipWith close actual [entry,peak,budget,cruiseEntry,cruiseBudget]))
    _ -> fail "malformed geometry reference"

append :: [(Int,J.Joined)] -> [Double] -> IO [(Int,J.Joined)]
append pending row = case row of
    [tag,_,_,_,_,_,_,_,dx,dy,dz,speed,acceleration,deviation,cruise] -> do
        movement <- make (J.Vector3 dx dy dz) speed acceleration deviation cruise
        let previous = case reverse pending of [] -> Nothing; (_,p):_ -> Just p
        joined <- right (J.joinSegment previous [] movement)
        checkGeometry (round tag,joined) row
        pure (pending ++ [(round tag,joined)])
    _ -> fail "malformed raw geometry input"

step :: (Int,[(Int,J.Joined)],Int) -> Record -> IO (Int,[(Int,J.Joined)],Int)
step (previous,held,chosenCount) (scenario,event,lazy,rows,expected,retained) = do
    let prefix = if scenario == previous then held else []
    check "geometry replay retains the same pending input identities"
        (isPrefixOf (map fst prefix) [round tag | tag:_ <- rows])
    mapM_ (uncurry checkGeometry) (zip prefix rows)
    window <- foldM append prefix (drop (length prefix) rows)
    selected <- right (W.select (if lazy then W.Lazy else W.Drain)
        [(item,J.constraintsOf joined) | item@(_,joined) <- window])
    let actual = [[fromIntegral (fst (W.payload choice)),
                    inSquareMillimetresPerSquareSecond (W.entrySquared choice),
                    inSquareMillimetresPerSquareSecond (W.peakSquared choice),
                    inSquareMillimetresPerSquareSecond (W.exitSquared choice)]
                | choice <- W.released selected]
        expectedSpeeds = map (take 4) expected
        remaining = map fst (W.retained selected)
    check ("geometry-to-window release agreement at " ++ show (scenario,event))
        (length actual == length expectedSpeeds
            && map (fst . W.payload) (W.released selected) == [round tag | tag:_ <- expected]
            && and (zipWith (\xs ys -> length xs == length ys && and (zipWith close xs ys)) actual expectedSpeeds))
    check "geometry-to-window retained suffix agreement" (map fst remaining == retained)
    pure (scenario,remaining,chosenCount + length actual)

run :: IO ()
run = do
    content <- readFile "research/generated/lookahead_geometry_v1_20261104T234356NYC_eb4246e2268c.txt"
    let rows = filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content)
    records <- traverse (maybe (fail "cannot parse geometry fixture") pure . readMaybe) rows
    check "geometry corpus complete" (length records == 3312)
    (_,_,count) <- foldM step (-1,[],0) records
    pythagorean <- make (J.Vector3 3 4 0) 100 100 0.1 0.5
    check "geometry uses physical length" (J.segmentLength pythagorean == millimetres 5)
    limitedSegment <- right (J.limitSegment (millimetresPerSecond 20) (millimetresPerSecondSquared 20) pythagorean)
    limitedJoined <- right (J.joinSegment Nothing [] limitedSegment)
    let clipped = W.inspectConstraints (J.constraintsOf limitedJoined)
    check "limiting physical acceleration clips the original auxiliary ceiling"
        (W.accelerationBudget clipped == squareMillimetresPerSquareSecond 200
            && W.cruiseBudget clipped == squareMillimetresPerSquareSecond 200)
    limitedTwice <- right (J.limitSegment (millimetresPerSecond 30) (millimetresPerSecondSquared 40) limitedSegment)
    check "weaker later limits do not relax a segment" (limitedTwice == limitedSegment)
    speedThenAcceleration <- right (J.limitSegment (millimetresPerSecond 30) (millimetresPerSecondSquared 100) pythagorean)
        >>= right . J.limitSegment (millimetresPerSecond 100) (millimetresPerSecondSquared 20)
    accelerationThenSpeed <- right (J.limitSegment (millimetresPerSecond 100) (millimetresPerSecondSquared 20) pythagorean)
        >>= right . J.limitSegment (millimetresPerSecond 30) (millimetresPerSecondSquared 100)
    check "independent physical limits commute" (speedThenAcceleration == accelerationThenSpeed)
    repeated <- right (J.limitSegment (millimetresPerSecond 30) (millimetresPerSecondSquared 20) speedThenAcceleration)
    check "physical limiting is idempotent" (repeated == speedThenAcceleration)
    let J.Vector3 x y z = J.unitDirection pythagorean
    check "normalized direction" (close (x*x+y*y+z*z) 1)
    first <- make (J.Vector3 5 0 0) 100 100 0.1 0.5 >>= right . J.joinSegment Nothing []
    straight <- make (J.Vector3 5 0 0) 100 100 0.1 0.5 >>= right . J.joinSegment (Just first) []
    reverse' <- make (J.Vector3 (-5) 0 0) 100 100 0.1 0.5 >>= right . J.joinSegment (Just first) []
    turn <- make (J.Vector3 0 5 0) 100 100 0.1 0.5 >>= right . J.joinSegment (Just first) []
    let entry = inSquareMillimetresPerSquareSecond . W.entryLimit . W.inspectConstraints . J.constraintsOf
    check "straight path propagates acceleration reachability" (entry straight == 1000)
    check "reversal requires stopping" (entry reverse' == 0)
    check "right-angle junction has a geometric cap" (entry turn > 0 && entry turn < entry straight)
    limited <- make (J.Vector3 5 0 0) 100 100 0.1 0.5
        >>= right . J.joinSegment (Just first) [squareSpeed (millimetresPerSecond 3)]
    check "external axes can tighten the junction" (entry limited == 9)
    stopped <- make (J.Vector3 5 0 0) 100 100 0.1 0.5
        >>= right . J.joinSegment (Just first) [squareMillimetresPerSquareSecond 0]
    check "external constraint can require a complete stop" (entry stopped == 0)
    short <- make (J.Vector3 0.01 0 0) 100 100 1 0.5 >>= right . J.joinSegment Nothing []
    shortTurn <- make (J.Vector3 0 0.01 0) 100 100 1 0.5 >>= right . J.joinSegment (Just short) []
    check "short segment is limited by mid-segment corner contact" (close (entry shortTurn) 0.5)
    rotatedFirst <- make (J.Vector3 0 0 5) 100 100 0.1 0.5 >>= right . J.joinSegment Nothing []
    rotatedTurn <- make (J.Vector3 0 5 0) 100 100 0.1 0.5 >>= right . J.joinSegment (Just rotatedFirst) []
    check "axis permutation preserves the junction constraint" (close (entry turn) (entry rotatedTurn))
    check "zero XYZ displacement is explicit rather than silently becoming an extruder move" $
        case J.segment (J.Spec (J.Vector3 (millimetres 0) (millimetres 0) (millimetres 0))
                (millimetresPerSecond 5) (millimetresPerSecondSquared 100) (millimetres 0.1) 0.5) of
            Left faults -> elem J.NonPositiveLength faults
            Right _ -> False
    check "independent malformed geometric inputs accumulate" $
        case J.segment (J.Spec (J.Vector3 (millimetres (0/0)) (millimetres 0) (millimetres 0))
                (millimetresPerSecond 0) (millimetresPerSecondSquared (-1)) (millimetres (-1)) 1) of
            Left faults -> length faults == 5
            Right _ -> False
    putStrLn ("junction: raw XYZ geometry and policy through lookahead; 144 scenarios / 3312 events / "
        ++ show count ++ " selected moves match upstream")
