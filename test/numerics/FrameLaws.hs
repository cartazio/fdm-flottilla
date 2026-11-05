-- Author: Carter Schonwald
module FrameLaws (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Fleetholm.Mechanics
import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Vector (Vector3 (..))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

data Machine
data Work
data Tool

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
near :: F.Point frame Double -> F.Point frame Double -> Bool
near a b = and (zipWith (\x y -> abs (inMillimetres (difference x y)) < 1e-10)
    (toList (F.coordinates a)) (toList (F.coordinates b)))

run :: IO ()
run = do
    forM_ [0/0,1/0,-1/0] $ \angle ->
        check "checked rotation rejects nonfinite input before model evaluation"
            ((F.checkedRotation F.X (F.radians angle) :: Either F.Problem (F.Transform Tool Work Double)) == Left F.NonFiniteAngle)
    forM_ [0,pi/6,-pi/3,pi/2] $ \angle -> do
        rotation <- right (F.checkedRotation F.Z (F.radians angle) :: Either F.Problem (F.Transform Work Machine Double))
        let work = F.compose (F.translation (F.vector (millimetres <$> Vector3 120 50 0))) rotation
            tool = F.translation (F.vector (millimetres <$> Vector3 130 70 40)) :: F.Transform Tool Machine Double
            tip = F.point (millimetres <$> Vector3 0 0 (-20)) :: F.Point Tool Double
            relative = F.relative tool work
        check "relative tool/work pose commutes with the machine frame"
            (near (F.applyPoint work (F.applyPoint relative tip)) (F.applyPoint tool tip))
        check "inverse recovers points" (near tip (F.applyPoint (F.inverse relative) (F.applyPoint relative tip)))
        check "composition preserves the action on points"
            (near (F.applyPoint (F.compose work relative) tip) (F.applyPoint work (F.applyPoint relative tip)))
        let velocity = F.vector (millimetresPerSecond <$> Vector3 1 2 3) :: F.Vector Tool Speed Double
            shifted = F.compose (F.translation (F.vector (millimetres <$> Vector3 10 20 30))) relative
        check "a static translation does not change vector coordinates"
            (F.components (F.applyVector shifted velocity) == F.components (F.applyVector relative velocity))
    quarter <- right (F.checkedRotation F.Z (F.radians (pi/2)) :: Either F.Problem (F.Transform Work Machine Double))
    let origin = F.point (millimetres <$> Vector3 0 0 0) :: F.Point Work Double
        offset = F.translation (F.vector (millimetres <$> Vector3 100 0 0))
    check "rotation/translation ordering has an independently known result"
        (near (F.applyPoint (F.compose quarter offset) origin) (F.point (millimetres <$> Vector3 0 100 0)))
    (control,_,errors) <- probe []
    check ("typed frame positive control: " ++ errors) (control == ExitSuccess)
    forM_ ["FRAME_COERCE","FRAME_COMPOSE","FRAME_VECTOR"] $ \mode -> do
        (status,_,diagnostic) <- probe ["-D" ++ mode]
        check ("GHC rejects " ++ mode ++ ": " ++ diagnostic)
            (status /= ExitSuccess && "Couldn't match" `isInfixOf` diagnostic)
    (pathControl,_,pathErrors) <- pointProbe []
    check ("typed point-path positive control: " ++ pathErrors) (pathControl == ExitSuccess)
    forM_ ["SAMPLE_FRAME","MOTION_FRAME","DERIVATIVE_POINT","VELOCITY_ACCELERATION","SPEED_PROGRESS",
           "POSE_FRAME","ANGLE_LENGTH","ANGULAR_LINEAR","ATTACHED_FRAME"] $ \mode -> do
        (status,_,diagnostic) <- pointProbe ["-D" ++ mode]
        check ("GHC rejects " ++ mode ++ ": " ++ diagnostic)
            (status /= ExitSuccess && "Couldn't match" `isInfixOf` diagnostic)
    putStrLn "frames: relative tool/work composition, inverse, vector action and three rejected type errors passed"
    putStrLn "point paths: GHC rejects frame coercions, point/derivative confusion and incompatible rate units"
  where
    probe flags = readProcessWithExitCode "ghc"
        (["-v0","-fno-code","-XGHC2024","-isrc/core","-ireference"] ++ flags
            ++ ["test/compile-fail/FrameProbe.hs"]) ""
    -- The AD dependency lives in Cabal's package environment, not the global
    -- GHC package database. Compile the actual sources with that environment.
    pointProbe flags = readProcessWithExitCode "cabal"
        (["exec","--offline","--","ghc","-v0","-fno-code","-XGHC2024","-isrc/core","-ireference","-package","ad"]
            ++ flags ++ ["test/compile-fail/PointPathProbe.hs"]) ""
