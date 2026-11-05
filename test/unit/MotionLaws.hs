{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module MotionLaws (run) where

import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Envelope qualified as Envelope
import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Mechanics
import Fleetholm.Motion.Prepare qualified as M
import Fleetholm.Motion.Window qualified as W
import Fleetholm.Motion.Trajectory qualified as T
import Control.Monad (foldM, unless)
import Data.List (isPrefixOf)
import Data.List.NonEmpty qualified as NE
import Fleetholm.Diagnostic (Located (..), Report (..))
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

policy :: IO E.Policy
policy = right $ E.policy $ E.Spec (millimetres 0.4) (squareMillimetres 2.4)
    (squareMillimetres 0.6) (millimetresPerSecond 20)
    (millimetresPerSecondSquared 200) (millimetres 50) (millimetresPerSecond 1)

spatial :: Double -> Double -> M.Request
spatial distance amount = M.SpatialRequest
    (J.Spec (J.Vector3 (millimetres distance) (millimetres 0) (millimetres 0))
        (millimetresPerSecond 100) (millimetresPerSecondSquared 1000) (millimetres 0.1) 0.5)
    (E.FilamentTravel (millimetres amount))

prepare :: E.Policy -> M.Request -> IO M.Prepared
prepare p request = case M.prepare p E.Ready request of
    M.Assessment _ result -> right result >>= maybe (fail "unexpected zero motion") pure

close :: Double -> Double -> Bool
close x y = abs (x-y) <= 1e-11 * maximum [1,abs x,abs y]

type Record = (Int,Int,Bool,[[Double]],[[Double]],[Int])

checkBounds :: (Int,M.Joined) -> [Double] -> IO ()
checkBounds (tag,joined) row = case row of
    referenceTag:distance:acceleration:expected -> do
        let spec = W.inspectConstraints (M.constraintsOf joined)
            actual = map inSquareMillimetresPerSquareSecond
                [W.entryLimit spec,W.peakLimit spec,W.accelerationBudget spec,W.cruiseEntryLimit spec,W.cruiseBudget spec]
        check "mixed-motion independently derived constraints agree" $
            tag == round referenceTag && close distance (inMillimetres (M.pathLength (M.preparedOf joined)))
                && close acceleration (inMillimetresPerSecondSquared (M.pathAcceleration (M.preparedOf joined)))
                && and (zipWith close actual (take 5 expected))
    _ -> fail "malformed mixed-motion bounds"

append :: E.Policy -> [(Int,M.Joined)] -> [Double] -> IO [(Int,M.Joined)]
append p pending row = case row of
    [tag,_,_,_,_,_,_,_,dx,dy,dz,de,speed,acceleration,deviation,mcr] -> do
        let amount = E.FilamentTravel (millimetres de)
            request = if dx == 0 && dy == 0 && dz == 0
                then M.FilamentRequest (millimetresPerSecond speed)
                    (millimetresPerSecondSquared (acceleration*(1-mcr))) amount
                else M.SpatialRequest (J.Spec (millimetres <$> J.Vector3 dx dy dz)
                    (millimetresPerSecond (min 300 speed)) (millimetresPerSecondSquared acceleration)
                    (millimetres deviation) mcr) amount
            previous = case reverse pending of [] -> Nothing; (_,x):_ -> Just x
        movement <- prepare p request
        joined <- right (M.join p previous movement)
        checkBounds (round tag,joined) row
        pure (pending ++ [(round tag,joined)])
    _ -> fail "malformed mixed-motion request"

step :: E.Policy -> (Int,[(Int,M.Joined)],Int) -> Record -> IO (Int,[(Int,M.Joined)],Int)
step p (previous,held,count) (scenario,event,lazy,rows,expected,retained) = do
    let prefix = if scenario == previous then held else []
    check "mixed-motion retains exact pending identities" (isPrefixOf (map fst prefix) [round tag | tag:_ <- rows])
    mapM_ (uncurry checkBounds) (zip prefix rows)
    pending <- foldM (append p) prefix (drop (length prefix) rows)
    selected <- right (W.select (if lazy then W.Lazy else W.Drain) [(x,M.constraintsOf joined) | x@(_,joined) <- pending])
    let actual = [[fromIntegral (fst (W.payload choice)),
                    inSquareMillimetresPerSquareSecond (W.entrySquared choice),
                    inSquareMillimetresPerSquareSecond (W.peakSquared choice),
                    inSquareMillimetresPerSquareSecond (W.exitSquared choice)] | choice <- W.released selected]
        remaining = map fst (W.retained selected)
    check ("mixed-motion selected speeds agree at " ++ show (scenario,event))
        (length actual == length expected && and (zipWith (\xs ys -> length xs == length ys && and (zipWith close xs ys)) actual expected))
    check "mixed-motion exact release and retention identities"
        (map (fst . W.payload) (W.released selected) == [round tag | tag:_ <- expected] && map fst remaining == retained)
    pure (scenario,remaining,count+length actual)

run :: IO ()
run = do
    p <- policy
    content <- readFile "research/generated/motion_reference_v1_20261105T000342NYC_cbdbfa10a2b3.txt"
    records <- traverse (maybe (fail "cannot parse mixed-motion fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "mixed-motion corpus complete" (length records == 396)
    (_,_,count) <- foldM (step p) (-1,[],0) records
    before <- prepare p (spatial 10 1) >>= right . M.join p Nothing
    retract <- prepare p (spatial 1 (-3))
    restricted <- right (M.join p (Just before) retract)
    let spec = W.inspectConstraints (M.constraintsOf restricted)
    check "extrusion acceleration limits reach both geometric budgets"
        (W.accelerationBudget spec == W.cruiseBudget spec
            && inSquareMillimetresPerSquareSecond (W.accelerationBudget spec) < 134)
    only <- prepare p (M.FilamentRequest (millimetresPerSecond 30)
        (millimetresPerSecondSquared 500) (E.FilamentTravel (millimetres (-2))))
    isolated <- right (M.join p (Just restricted) only)
    after <- prepare p (spatial 10 1) >>= right . M.join p (Just isolated)
    let entry = W.entryLimit . W.inspectConstraints . M.constraintsOf
    check "filament-only transition imposes a stop at both sides"
        (entry isolated == squareMillimetresPerSquareSecond 0 && entry after == squareMillimetresPerSquareSecond 0)
    batch <- right (W.select W.Drain [(x,M.constraintsOf x) | x <- [before,restricted,isolated,after]])
    check "mixed spatial and filament-only requests pass lookahead" (length (W.released batch) == 4 && null (W.retained batch))
    check "filament-only motion takes physical limits from the extruder"
        (M.pathAcceleration only == millimetresPerSecondSquared 200
            && M.pathSpeed only == millimetresPerSecond 20 && M.pathLength only == millimetres 2)
    check "zero filament request produces no planner input" $
        case M.prepare p E.Cold (M.FilamentRequest (millimetresPerSecond 10)
                (millimetresPerSecondSquared 500) (E.FilamentTravel (millimetres 0))) of
            M.Assessment [] (Right Nothing) -> True
            _ -> False
    putStrLn "motion: admission limits precede geometry, mixed XYZE/filament paths select through lookahead"
    -- The frontend is a client of the library boundary. Modal state has already
    -- produced absolute targets; this test adapter supplies one fixed machine policy.
    (IR.Program nodes,_) <- case G.run G.initial (G.interpretText "mixed.gcode"
            "G90\nM83\nG1 X10 E1 F6000\nG1 X20 E2\nG1 E-2 F1800\nG1 E2\nG1 X30 E1 F6000\n") of
        Report [] result -> right result
        _ -> fail "unexpected frontend diagnostics"
    let lower (position,pending) (Located _ node) = case node of
            IR.Move move -> do
                let IR.XYZE dx dy dz de = (-) <$> IR.coordinates (IR.target move) <*> IR.coordinates position
                    request = if dx == 0 && dy == 0 && dz == 0
                        then M.FilamentRequest (millimetresPerSecond (IR.millimetersPerSecond (IR.speed move)))
                            (millimetresPerSecondSquared 500) (E.FilamentTravel (millimetres de))
                        else M.SpatialRequest (J.Spec (millimetres <$> J.Vector3 dx dy dz)
                            (millimetresPerSecond (IR.millimetersPerSecond (IR.speed move)))
                            (millimetresPerSecondSquared 1000) (millimetres 0.1) 0.5)
                            (E.FilamentTravel (millimetres de))
                    previous = case reverse pending of [] -> Nothing; x:_ -> Just x
                prepared <- prepare p request
                joined <- right (M.join p previous prepared)
                pure (IR.target move,pending ++ [joined])
            _ -> fail "unexpected non-motion frontend node"
    (final,compiled) <- foldM lower (IR.origin,[]) nodes
    planned <- right (W.select W.Drain [(x,M.constraintsOf x) | x <- compiled])
    check "G-code frontend composes through mixed-motion lookahead"
        (IR.coordinates final == IR.XYZE 30 0 0 4 && length (W.released planned) == 5 && null (W.retained planned))
    let exactBound = squareMillimetresPerSquareSecond . toRational . inSquareMillimetresPerSquareSecond
        exactInput choice =
            let movement = M.preparedOf (W.payload choice)
            in right (Envelope.segment (millimetres (toRational (inMillimetres (M.pathLength movement))))
                (millimetresPerSecondSquared (toRational (inMillimetresPerSecondSquared (M.pathAcceleration movement))))
                (exactBound (W.entrySquared choice)) (exactBound (W.peakSquared choice)) (exactBound (W.exitSquared choice)))
    exactPath <- traverse exactInput (W.released planned) >>= maybe (fail "empty G-code path") pure . NE.nonEmpty
    envelope <- right (Envelope.reconcile (Envelope.Anchors (Just (squareMillimetresPerSquareSecond 0))
        (Just (squareMillimetresPerSquareSecond 0))) exactPath)
    profiles <- traverse (right . T.timePlan . Envelope.trajectory) (Envelope.resolved envelope)
    check "G-code mixed motion lowers through exact envelopes to timed phases"
        (length profiles == 5 && all ((> seconds 0) . T.totalTime) profiles)
    putStrLn ("motion: 18 scenarios / 396 events / " ++ show count ++ " mixed moves match upstream; G-code integration passed")
    putStrLn "motion: G-code integration also lowers through the exact envelope alternative to timed phases"
