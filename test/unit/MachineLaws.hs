-- Author: Carter Schonwald
module MachineLaws (run, machine) where

import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Vector
import Control.Monad (forM_, unless)
import Data.Bits (testBit)
import Data.List (isPrefixOf)
import Data.List.NonEmpty qualified as NE
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

machine :: M.Transform -> IO M.Machine
machine transform = do
    xy <- right (M.interval (millimetres 0) (millimetres 235))
    z <- right (M.interval (millimetres 0) (millimetres 250))
    right (M.machine transform (Vector3 xy xy z) (millimetresPerSecond 5) (millimetresPerSecondSquared 100))

point :: Double -> Double -> Double -> M.ToolPosition Double
point x y z = M.ToolPosition (millimetres <$> Vector3 x y z)

data Reference = Admission Int Int [Double] [Double] | Inverse Int [Double] [Double]
    deriving Read

reference :: Reference -> IO ()
reference record = case record of
    Admission kind mask [sx,sy,sz,x,y,z] [expectedCode,v,a] -> do
        model <- machine (if kind == 0 then M.Cartesian else M.CoreXY)
        let known = M.establish [axis | axis <- [M.X,M.Y,M.Z], testBit mask (fromEnum axis)] M.unknown
        case M.admit model known (point sx sy sz) (point x y z) of
            Left errors -> do
                let code = case NE.head errors of M.MustReference _ -> 1; M.OutsideBounds _ -> 2; _ -> -1
                check "machine admission agrees with upstream first error class" (expectedCode /= 0 && code == expectedCode)
            Right limits -> do
                check "machine admission agrees with upstream acceptance" (expectedCode == 0)
                let actual = case limits of
                        Nothing -> [0,0]
                        Just (M.Limits speed acceleration) ->
                            [inMillimetresPerSecond speed,inMillimetresPerSecondSquared acceleration]
                    near p q = abs (p-q) <= 1e-11*maximum [1,abs p,abs q]
                check "machine path limits agree with upstream" (and (zipWith near actual [v,a]))
    Inverse kind [a,b,z] expected -> do
        let M.ToolPosition (Vector3 x y z') = M.fromActuators (if kind == 0 then M.Cartesian else M.CoreXY)
                (M.ActuatorPosition (millimetres <$> Vector3 a b z))
        check "inverse actuator coordinates agree with actual upstream calc_position"
            (map inMillimetres [x,y,z'] == expected)
    _ -> fail "malformed machine fixture"

run :: IO ()
run = do
    content <- readFile "research/generated/machine_reference_v1_20261105T003021NYC_2d11a7d066f1.txt"
    records <- traverse (maybe (fail "cannot parse machine fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "machine fixture complete" (length records == 246)
    mapM_ reference records
    forM_ [M.Cartesian,M.CoreXY] $ \transform ->
        forM_ [Vector3 x y z | x <- [-235,0,235], y <- [-235,0,235], z <- [0,1,250]] $ \values -> do
            let tool = M.ToolPosition (millimetres <$> (values :: Vector3 Rational))
            check "actuator transform roundtrip is exact over rationals" (M.fromActuators transform (M.toActuators transform tool) == tool)
    let M.ActuatorPosition (Vector3 a b z) = M.toActuators M.CoreXY (M.ToolPosition (millimetres <$> Vector3 (3 :: Rational) 4 12))
    check "CoreXY has sum/difference actuators" (a == millimetres 7 && b == millimetres (-1) && z == millimetres 12)
    cart <- machine M.Cartesian
    let xyKnown = M.establish [M.X,M.Y] M.unknown
        allKnown = M.establish [M.Z] xyKnown
    check "unknown axes cannot be inferred from bounds" $
        case M.admit cart M.unknown (point 0 0 0) (point 1 2 0) of
            Left problems -> length problems == 2 && elem (M.MustReference M.X) problems && elem (M.MustReference M.Y) problems
            _ -> False
    flat <- right (M.admit cart xyKnown (point 0 0 0) (point 10 20 0))
    check "unmoved unknown Z does not prevent XY admission" (flat == Nothing)
    check "forgetting one axis preserves the others"
        (M.isReferenced M.X (M.forget [M.Z] allKnown) && not (M.isReferenced M.Z (M.forget [M.Z] allKnown)))
    check "destination bounds accumulate on independent axes" $
        case M.admit cart allKnown (point 0 0 0) (point 236 (-1) 251) of
            Left problems -> length problems == 3
            _ -> False
    vertical <- right (M.admit cart allKnown (point 0 0 0) (point 0 0 10))
    check "vertical path inherits Z limits"
        (vertical == Just (M.Limits (millimetresPerSecond 5) (millimetresPerSecondSquared 100)))
    diagonal <- right (M.admit cart allKnown (point 0 0 0) (point 3 4 12))
    check "Z-axis ceiling scales by path distance per Z travel" $
        case diagonal of
            Just (M.Limits speed acceleration) ->
                abs (inMillimetresPerSecond speed-5*13/12) < 1e-12
                    && abs (inMillimetresPerSecondSquared acceleration-100*13/12) < 1e-12
            _ -> False
    putStrLn "machine: 192 Cartesian/CoreXY admission cases and 54 inverse-coordinate cases match actual host methods"
    putStrLn "machine: exact transform roundtrips, explicit reference knowledge, accumulated axis faults and coherent Z limits passed"
