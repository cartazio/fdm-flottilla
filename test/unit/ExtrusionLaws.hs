-- Author: Carter Schonwald
module ExtrusionLaws (run) where

import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Motion.Window qualified as W
import Fleetholm.Mechanics
import Control.Monad (forM_, unless)
import Data.List (isPrefixOf)
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

policySpec :: E.Spec
policySpec = E.Spec (millimetres 0.4) (squareMillimetres 2.4)
    (squareMillimetres 0.6) (millimetresPerSecond 20)
    (millimetresPerSecondSquared 200) (millimetres 50) (millimetresPerSecond 1)

spatial :: J.Vector3 Double -> IO E.Path
spatial displacement = E.Spatial <$> right (J.segment (J.Spec
    (millimetres <$> displacement) (millimetresPerSecond 100)
    (millimetresPerSecondSquared 1000) (millimetres 0.1) 0.5))

inspect :: E.Assessment -> IO E.Admission
inspect (E.Assessment _ result) = right result

close :: Double -> Double -> Bool
close x y = abs (x-y) <= 1e-11 * maximum [1,abs x,abs y]

reference :: ([Double],[Double]) -> IO Bool
reference (inputs,expected) = case (inputs,expected) of
    ([x,y,z,amount,ready,corner],[code,v,a,bound]) -> do
        policy <- right (E.policy (policySpec { E.instantaneousFilamentSpeed = millimetresPerSecond corner }))
        path <- if x == 0 && y == 0 && z == 0 then pure E.FilamentOnly else spatial (J.Vector3 x y z)
        previousPath <- spatial (J.Vector3 10 0 0)
        previous <- inspect (E.admit policy E.Ready previousPath (E.FilamentTravel (millimetres 1)))
        let E.Assessment _ result = E.admit policy (if ready == 1 then E.Ready else E.Cold)
                path (E.FilamentTravel (millimetres amount))
        case result of
            Left problems -> do
                let firstExpected = case code of
                        1 -> E.TooCold
                        2 -> E.ExcessiveFilamentTravel
                        3 -> E.ExcessiveCrossSection
                        _ -> error "reference unexpectedly accepted a rejected move"
                check ("upstream admission fault present: " ++ show inputs) (code /= 0 && elem firstExpected problems)
                pure False
            Right admitted -> do
                check ("upstream admission acceptance: " ++ show inputs) (code == 0)
                let actual = case E.pathLimits admitted of
                        Nothing -> [0,0]
                        Just (E.Limits speed acceleration) ->
                            [inMillimetresPerSecond speed,inMillimetresPerSecondSquared acceleration]
                check "upstream filament limits transformed to path limits" (and (zipWith close actual [v,a]))
                selected <- right (E.junctionLimit policy previous admitted (squareMillimetresPerSquareSecond 10000))
                check "upstream extrusion junction constraint" (close (inSquareMillimetresPerSquareSecond selected) bound)
                pure True
    _ -> fail "malformed extrusion fixture"

run :: IO ()
run = do
    content <- readFile "research/generated/extrusion_reference_v1_20261104T235607NYC_06f828323c3e.txt"
    records <- traverse (maybe (fail "cannot parse extrusion fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "extrusion reference corpus complete" (length records == 630)
    accepted <- length . filter id <$> traverse reference records
    policy <- right (E.policy policySpec)
    xy <- spatial (J.Vector3 10 0 0)
    vertical <- spatial (J.Vector3 0 0 10)
    let feed permission path amount = E.admit policy permission path (E.FilamentTravel (millimetres amount))
        hot = feed E.Ready
    deposit <- inspect (hot xy 1)
    heavier <- inspect (hot xy 2.5)
    external <- right (E.junctionLimit policy deposit heavier (squareMillimetresPerSquareSecond 10000))
    case xy of
        E.FilamentOnly -> fail "expected a spatial test path"
        E.Spatial segment -> do
            previous <- right (J.joinSegment Nothing [] segment)
            joined <- right (J.joinSegment (Just previous) [external] segment)
            check "extrusion speed-jump ceiling composes with geometric reachability"
                (W.entryLimit (W.inspectConstraints (J.constraintsOf joined)) == external)
    check "deposition ratio has a named semantic boundary" (E.filamentPerPath deposit == 0.1)
    check "ordinary deposition has no extrude-only cap" (E.pathLimits deposit == Nothing)
    check "forward XY deposition permits pressure advance" (E.pressureAdvanceEligible deposit)
    retract <- inspect (hot xy (-1))
    check "retraction transforms filament limits into path limits" $
        E.pathLimits retract == Just (E.Limits (millimetresPerSecond 200) (millimetresPerSecondSquared 2000))
    check "retraction disables pressure advance" (not (E.pressureAdvanceEligible retract))
    zfeed <- inspect (hot vertical 1)
    check "vertical-only extrusion uses filament limits" (E.pathLimits zfeed == E.pathLimits retract)
    only <- inspect (hot E.FilamentOnly (-2))
    check "extrusion-only path uses absolute filament travel" (E.filamentPerPath only == -1)
    check "extrusion-only caps preserve configured units" $
        E.pathLimits only == Just (E.Limits (millimetresPerSecond 20) (millimetresPerSecondSquared 200))
    idle <- inspect (feed E.Cold E.FilamentOnly 0)
    check "zero extrusion does not require thermal permission" (E.filamentPerPath idle == 0 && E.pathLimits idle == Nothing)
    check "independent cold and excessive-distance failures accumulate" $
        case feed E.Cold E.FilamentOnly 51 of
            E.Assessment [] (Left errors) -> length errors == 2 && elem E.TooCold errors && elem E.ExcessiveFilamentTravel errors
            _ -> False
    tiny <- spatial (J.Vector3 0.01 0 0)
    check "small-deposit exception remains visible even on cold failure" $
        case feed E.Cold tiny 0.05 of
            E.Assessment [E.SmallDepositException] (Left errors) -> elem E.TooCold errors
            _ -> False
    check "excess cross-section rejects an ordinary long deposit" $
        case hot xy 3 of
            E.Assessment [] (Left errors) -> elem E.ExcessiveCrossSection errors
            _ -> False
    check "policy validation accumulates independent fields" $
        case E.policy (policySpec { E.nozzleDiameter = millimetres 0,
                E.filamentArea = squareMillimetres (-1), E.filamentSpeedLimit = millimetresPerSecond (0/0) }) of
            Left errors -> length errors == 3
            Right _ -> False
    check "nonfinite filament input is rejected at admission" $
        case hot xy (0/0) of
            E.Assessment [] (Left errors) -> elem E.InvalidFilamentTravel errors
            _ -> False
    -- v_E = r*v_path. The discontinuity in v_E at a junction is
    -- (r_after-r_before)*v_junction, so its allowed magnitude constrains v².
    forM_ [-2,-0.1,0,0.1,0.2] $ \before ->
        forM_ [-2,-0.1,0,0.1,0.2] $ \after -> do
            a <- inspect (hot xy before)
            b <- inspect (hot xy after)
            let cap = squareMillimetresPerSquareSecond 10000
            bound <- right (E.junctionLimit policy a b cap)
            reverseBound <- right (E.junctionLimit policy b a cap)
            let speed = sqrt (inSquareMillimetresPerSquareSecond bound)
                jump = abs (E.filamentPerPath b-E.filamentPerPath a)*speed
            check "filament speed jump is bounded" (jump <= 1+1e-12)
            check "junction bound is symmetric and never relaxes its input" (bound == reverseBound && bound <= cap)
            check "equal ratios preserve the input cap" (before /= after || bound == cap)
    putStrLn "extrusion: role-aware quantities, admission, accumulated faults, surviving notices, and junction speed-jump laws passed"
    putStrLn ("extrusion: 630 upstream admission cases; caps and junctions for " ++ show accepted ++ " accepted cases agree")
