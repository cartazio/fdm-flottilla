{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module MotionAuditLaws (run) where

import Fleetholm.Clock qualified as K
import Fleetholm.Motion.InputShaper qualified as I
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Audit qualified as A
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.ShapedPath qualified as H
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Vector (Vector3 (..))
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.IR qualified as IR
import MachineLaws qualified
import ShapedPathLaws qualified as Fixture

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

data Motor

run :: IO ()
run = do
    forM_ [(p,v,a,dt) | p <- [0,1,20], v <- [-10,0,10], a <- [-100,0,100], dt <- [1/100,1/10,1]] $ \(p,v,a,dt) -> do
        phase <- right (P.phase (seconds dt) (IR.XYZE (millimetres p) (millimetres 0) (millimetres 0) (millimetres 0))
            (IR.XYZE (millimetresPerSecond v) (millimetresPerSecond 0) (millimetresPerSecond 0) (millimetresPerSecond 0))
            (IR.XYZE (millimetresPerSecondSquared a) (millimetresPerSecondSquared 0) (millimetresPerSecondSquared 0) (millimetresPerSecondSquared 0)))
        let range = A.positionRange M.Cartesian A.ToolX phase
            low = A.minimumAt range
            high = A.maximumAt range
        forM_ [low,high] $ \witness -> do
            check "extremum witness lies inside the interval" (A.localTime witness >= seconds 0 && A.localTime witness <= seconds dt)
            check "extremum witness evaluates to its claimed position"
                (case P.sample phase (A.localTime witness) of
                    Just (IR.XYZE x _ _ _) -> x == A.value witness
                    Nothing -> False)
        forM_ [0..20 :: Integer] $ \n -> do
            let t = dt * fromInteger n / 20
                actual = millimetres (p+v*t+a*t*t/2)
            check "dense independent samples lie in the exact range" (A.value low <= actual && actual <= A.value high)
    tangent <- right (P.phase (seconds 1) (pure (millimetres 0))
        (IR.XYZE (millimetresPerSecond 2) (millimetresPerSecond 0) (millimetresPerSecond 0) (millimetresPerSecond 0))
        (IR.XYZE (millimetresPerSecondSquared (-4)) (millimetresPerSecondSquared 0) (millimetresPerSecondSquared 0) (millimetresPerSecondSquared 0)))
    let peak = A.maximumAt (A.positionRange M.Cartesian A.ToolX tangent)
    check "interior overshoot is visible although both endpoints are zero"
        (A.localTime peak == seconds (1/2) && A.value peak == millimetres (1/2))
    limits <- right (A.limits (A.Within A.ToolX (millimetres 0) (millimetres (1/4)) :|
        [A.SpeedAtMost A.ToolX (millimetresPerSecond 1), A.AccelerationAtMost A.ToolX (millimetresPerSecondSquared 3)]))
    check "independent position speed and acceleration violations accumulate"
        (length (A.checkPhase limits M.Cartesian tangent) == 3)
    norms
    integration
    putStrLn "motion audit: 81 exact phase ranges, attained extrema, independent constraints, shaped overshoot, join policies and admission provenance passed"

norms :: IO ()
norms = do
    phase <- right (P.phase (seconds 1) (pure (millimetres 0))
        (millimetresPerSecond <$> IR.XYZE 3 4 0 0)
        (millimetresPerSecondSquared <$> IR.XYZE 3 4 0 0))
    exact <- right (A.limits (A.SpatialSpeedAtMost (millimetresPerSecond 10) :|
        [A.SpatialAccelerationAtMost (millimetresPerSecondSquared 5)]))
    check "norm bounds admit exact equality without sqrt rounding" (null (A.checkPhase exact M.Cartesian phase))
    low <- right (A.limits (A.SpatialSpeedAtMost (millimetresPerSecond 9) :|
        [A.SpatialAccelerationAtMost (millimetresPerSecondSquared 4)]))
    check "spatial norms include all XYZ components" (length (A.checkPhase low M.Cartesian phase) == 2)
    motor <- right (A.limits (A.SpeedAtMost A.MotorA (millimetresPerSecond 12) :| []))
    check "actuator constraints use the chosen kinematics"
        (null (A.checkPhase motor M.Cartesian phase) && length (A.checkPhase motor M.CoreXY phase) == 1)
    check "empty constraints permit join-only analysis" (A.limits ([] :: [A.Constraint]) == Right mempty)
    forM_ [M.Cartesian,M.CoreXY] $ \transform -> do
        check "constraint composition preserves every independent diagnostic"
            (A.checkPhase (low <> motor) transform phase == A.checkPhase low transform phase ++ A.checkPhase motor transform phase)
        check "constraint conjunction has an identity" (null (A.checkPhase mempty transform phase)
            && mempty <> low == low && low <> mempty == low)
    zero <- right (A.limits (A.SpatialSpeedAtMost (millimetresPerSecond 0) :|
        [A.SpatialAccelerationAtMost (millimetresPerSecondSquared 0)]))
    stationary <- right (P.phase (seconds 1) (pure (millimetres 0))
        (pure (millimetresPerSecond 0)) (pure (millimetresPerSecondSquared 0)))
    check "zero norm bounds admit only stationary motion"
        (null (A.checkPhase zero M.CoreXY stationary) && length (A.checkPhase zero M.CoreXY phase) == 2)
    case A.limits (A.Within A.ToolX (millimetres 2) (millimetres 1) :|
            [A.SpeedAtMost A.Extrusion (millimetresPerSecond (-1)), A.SpatialAccelerationAtMost (millimetresPerSecondSquared (-1))]) of
        Left faults -> check "independent configuration faults accumulate" (length faults == 3)
        _ -> fail "invalid constraints admitted"

integration :: IO ()
integration = do
    source <- Fixture.compile "G1 X1 F600\nM400"
    signed <- right (I.kernel ((seconds 0,2) :| [(seconds (1/100),-1)]))
    shaped <- right (H.shape H.DrainAtBarriers (Vector3 signed mempty mempty) source)
    inside <- right (A.limits (A.Within A.ToolX (millimetres 0) (millimetres 1) :| []))
    edgeSource <- Fixture.compile "G1 X235 F600\nM400"
    edge <- right (H.shape H.DrainAtBarriers (Vector3 signed mempty mempty) edgeSource)
    model <- MachineLaws.machine M.Cartesian
    let machineLimits = A.fromMachine model
    check "machine configuration supplies workspace and vertical constraints"
        (length (A.constraints machineLimits) == 5)
    case A.admit A.WarnVelocityJumps machineLimits M.Cartesian edge of
        A.Report _ (Left failures) -> do
            check "source-valid endpoint does not hide shaped overshoot" (any isUpper failures)
            let peaks = [fromRational (inMillimetres (A.value witness)) :: Double |
                    finding <- foldr (:) [] failures, A.AbovePosition A.ToolX _ witness <- [A.violation finding]]
            putStrLn ("motion audit: a nominal 235 mm endpoint produces shaped maximum " ++ show (maximum peaks) ++ " mm")
        _ -> fail "signed shaped overshoot was admitted"
    generous <- right (A.limits (A.Within A.ToolX (millimetres (-1)) (millimetres 2) :|
        [A.SpatialSpeedAtMost (millimetresPerSecond 100), A.SpatialAccelerationAtMost (millimetresPerSecondSquared 10000)]))
    case A.admit A.WarnVelocityJumps generous M.CoreXY shaped of
        A.Report _ (Right admitted) -> do
            check "admission retains the exact checked contract" (A.admittedTrack admitted == shaped
                && A.admittedLimits admitted == generous && A.admittedTransform admitted == M.CoreXY
                && A.admittedJoinPolicy admitted == A.WarnVelocityJumps)
            pitch <- right (S.pitch (millimetres (1/80)))
            precision <- right (S.precision (seconds (1/1000000000)))
            (_,cursor) <- right (A.steps P.MotorA precision (S.grid pitch (millimetres 0) :: S.Grid Length Motor)
                (S.stepIndex 0) (K.printTime (seconds 10)) admitted)
            check "admitted path reaches certified crossings under its checked transform"
                (S.stepCount (S.index cursor) == 80 && S.position cursor == millimetres 1)
        _ -> fail "generous shaped limits rejected"
    cornerSource <- Fixture.compile "G1 X10 F600\nG1 Y10\nM400"
    corner <- right (H.shape H.ContinuousAnnotations (Vector3 mempty mempty mempty) cornerSource)
    case A.admit A.RequireContinuousVelocity mempty M.Cartesian corner of
        A.Report [] (Left failures) -> check "join-only admission needs no dummy numerical constraint" (all isJump failures)
        _ -> fail "join-only policy was skipped"
    high <- right (A.limits (A.SpatialSpeedAtMost (millimetresPerSecond 100) :|
        [A.SpatialAccelerationAtMost (millimetresPerSecondSquared 10000)]))
    case (A.admit A.WarnVelocityJumps high M.Cartesian corner,A.admit A.RequireContinuousVelocity high M.Cartesian corner) of
        (A.Report warnings (Right _),A.Report [] (Left failures)) -> do
            check "corner velocity joins are warnings or failures according to the explicit policy"
                (not (null warnings) && all isJump warnings && all isJump failures)
            check "join warnings are retained when another independent constraint fails"
                (case A.admit A.WarnVelocityJumps inside M.Cartesian corner of
                    A.Report retained (Left _) -> retained == warnings
                    _ -> False)
        _ -> fail "join policies conflated"
    straight <- right (H.shape H.ContinuousAnnotations (Vector3 mempty mempty mempty) source)
    case A.admit A.RequireContinuousVelocity high M.Cartesian straight of
        A.Report [] (Right _) -> pure ()
        _ -> fail "continuous straight trajectory rejected"
    empty <- Fixture.compile "" >>= right . H.shape H.ContinuousAnnotations (Vector3 mempty mempty mempty)
    elsewhere <- right (A.limits (A.Within A.ToolX (millimetres 1) (millimetres 2) :| []))
    case A.admit A.WarnVelocityJumps elsewhere M.Cartesian empty of
        A.Report [] (Left (finding :| [])) -> check "empty programs still check their initial workspace position"
            (A.evidence finding == A.InitialPosition && A.observedAt finding == seconds 0)
        _ -> fail "empty-program position escaped admission"
  where
    isUpper finding = case A.violation finding of A.AbovePosition A.ToolX _ _ -> True; _ -> False
    isJump finding = case A.violation finding of A.VelocityJump _ _ -> True; _ -> False
