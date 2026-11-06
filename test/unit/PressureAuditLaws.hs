-- Author: Carter Schonwald
module PressureAuditLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Audit qualified as Motion
import Fleetholm.Motion.Path qualified as Geometry
import Fleetholm.Motion.Pressure.Advance qualified as P
import Fleetholm.Motion.Pressure.Audit qualified as A
import Fleetholm.Motion.Pressure.Path qualified as Path
import Fleetholm.Motion.Steps qualified as S
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Fleetholm.IR qualified as IR

data Extruder
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

accepted :: A.Report a -> IO a
accepted (A.Report _ result) = right result
rejected :: A.Report a -> IO [A.Finding]
rejected (A.Report _ result) = case result of Left faults -> pure (NE.toList faults); Right _ -> fail "expected pressure rejection"

run :: IO ()
run = do
    check "independent malformed limits accumulate" (case A.limits
        [A.Within (millimetres 2) (millimetres 1),A.SpeedAtMost (millimetresPerSecond (-1)),A.AccelerationAtMost (millimetresPerSecondSquared (-1))] of
        Left problems -> NE.length problems == 3
        Right _ -> False)
    limits <- right (A.limits [A.Within (millimetres 0) (millimetres 1),A.SpeedAtMost (millimetresPerSecond 1),A.AccelerationAtMost (millimetresPerSecondSquared 0)])
    line <- right (P.piece (seconds 1) (millimetresPerSecond 1) (millimetresPerSecondSquared 0) (seconds 0) P.Eligible)
    let linear = P.compile P.Symbolic P.Disabled (P.restExtended (millimetres 0) (line :| []))
    admitted <- accepted (A.admit A.WarnVelocityJumps limits linear)
    check "closed limits admit exact position/speed/acceleration equality" (A.admittedCurve admitted == linear)
    strict <- rejected (A.admit A.RequireContinuousVelocity limits linear)
    check "strict policy reports both exterior velocity jumps" (length strict == 2 && all isJump strict)
    zeroSpeed <- right (A.limits [A.SpeedAtMost (millimetresPerSecond 0)])
    case A.admit A.WarnVelocityJumps zeroSpeed linear of
        A.Report warnings (Left faults) -> check "velocity warnings survive independent bound failure" (length warnings == 2 && not (null faults))
        _ -> fail "expected both warnings and errors"
    ramp <- right (P.piece (seconds 1) (millimetresPerSecond 0) (millimetresPerSecondSquared 2) (seconds (1/20)) P.Eligible)
    window <- right (P.window (seconds (1/25)))
    let source = P.restExtended (millimetres 0) (ramp :| [])
        nominal = P.compile P.Symbolic P.Disabled source
        transformed = P.compile P.Symbolic (P.Smoothed window) source
    positionLimit <- right (A.limits [A.Within (millimetres 0) (millimetres 1)])
    _ <- accepted (A.admit A.WarnVelocityJumps positionLimit nominal)
    failures <- rejected (A.admit A.RequireContinuousVelocity positionLimit transformed)
    check "pressure advance can exceed a nominally satisfied position bound" (any isAbove failures)
    forM_ failures $ \finding -> case A.violation finding of
        A.AbovePosition cap actual -> check "reported pressure bound witness agrees exactly with the integral evaluator"
            (actual > cap && actual == P.sample (P.Smoothed window) source (A.observedAt finding))
        other -> fail ("unexpected pressure position failure: " ++ show other)
    dynamicLimits <- right (A.limits [A.SpeedAtMost (millimetresPerSecond 1),A.AccelerationAtMost (millimetresPerSecondSquared 2)])
    dynamicFailures <- rejected (A.admit A.RequireContinuousVelocity dynamicLimits transformed)
    check "transformed speed and acceleration limits both produce witnesses"
        (any (\f -> case A.violation f of A.SpeedExceeded _ _ -> True; _ -> False) dynamicFailures
        && any (\f -> case A.violation f of A.AccelerationExceeded _ _ -> True; _ -> False) dynamicFailures)
    mapM_ validateWitness (failures ++ dynamicFailures)
    forM_ (P.polynomials transformed) $ \p -> do
        check "constraint composition is conjunction with independent diagnostic retention"
            (A.checkPolynomial (positionLimit <> dynamicLimits) p == A.checkPolynomial positionLimit p ++ A.checkPolynomial dynamicLimits p)
        check "empty limits are the conjunction identity" (null (A.checkPolynomial mempty p))
    loose <- right (A.limits [A.Within (millimetres (-1)) (millimetres 2),A.SpeedAtMost (millimetresPerSecond 20),A.AccelerationAtMost (millimetresPerSecondSquared 1000)])
    smooth <- accepted (A.admit A.RequireContinuousVelocity loose transformed)
    check "admission retains the exact curve, limits and join policy"
        (A.admittedCurve smooth == transformed && A.admittedLimits smooth == loose && A.admittedJoinPolicy smooth == A.RequireContinuousVelocity)
    pitch <- right (S.pitch (millimetres (1/80)))
    precision <- right (S.precision (seconds (1/1000000000)))
    let grid = S.grid pitch (millimetres 0) :: S.Grid Length Extruder
        origin = C.printTime (seconds 7)
    checked <- right (A.steps precision grid (S.stepIndex 0) origin smooth)
    direct <- right (Path.stepsCompiled precision grid (S.stepIndex 0) origin transformed)
    check "admitted stepping lowers exactly the retained curve" (checked == direct)
    emptyFailures <- rejected (A.admit A.RequireContinuousVelocity positionLimit (P.compile P.Symbolic P.Disabled (P.stationary (millimetres 2))))
    check "stationary empty input still checks its coordinate" (length emptyFailures == 1)
    _ <- accepted (A.admit A.RequireContinuousVelocity mempty (P.compile P.Symbolic P.Disabled (P.stationary (millimetres 2))))
    quadraticAgreement
    putStrLn ("pressure audit: position-bound counterexample (nominal seconds, actual mm)="
        ++ show [(inSeconds (A.observedAt finding),inMillimetres actual) | finding <- failures, A.AbovePosition _ actual <- [A.violation finding]])
    putStrLn "pressure audit: exact bound equality, independent diagnostics, surviving warnings, exterior joins, nominal-versus-transformed overshoot, witness replay and admitted stepping passed"
  where
    isJump finding = case A.violation finding of A.VelocityJump _ _ -> True; _ -> False
    isAbove finding = case A.violation finding of A.AbovePosition _ _ -> True; _ -> False

validateWitness :: A.Finding -> IO ()
validateWitness finding = case A.evidence finding of
    A.OnPolynomial p -> do
        let local = difference (A.observedAt finding) (P.polynomialStart p)
        check "witness lies in its physical polynomial interval" (local >= seconds 0 && local <= P.polynomialDuration p)
        check "witness value is exact and violates its stated constraint" (case A.violation finding of
            A.BelowPosition cap actual -> actual < cap && P.evaluatePolynomial p local == Just actual
            A.AbovePosition cap actual -> actual > cap && P.evaluatePolynomial p local == Just actual
            A.SpeedExceeded cap actual -> absolute actual > cap && P.polynomialVelocity p local == Just actual
            A.AccelerationExceeded cap actual -> absolute actual > cap && P.polynomialAcceleration p local == Just actual
            A.VelocityJump _ _ -> False)
    _ -> fail "expected polynomial witness"
  where absolute x = if x < scale 0 x then scale (-1) x else x

-- Differential admission against the existing attained-extrema quadratic
-- calculation, which does not use polynomial root sign decomposition.
quadraticAgreement :: IO ()
quadraticAgreement = do
    let cases = [(v,a,dt) | v <- [-2,0,2], a <- [-4,0,4], dt <- [1/4,1/2,1]]
        pairs = [(A.Within (millimetres (-1/2)) (millimetres (1/2)),Motion.Within Motion.Extrusion (millimetres (-1/2)) (millimetres (1/2))),
            (A.SpeedAtMost (millimetresPerSecond 1),Motion.SpeedAtMost Motion.Extrusion (millimetresPerSecond 1)),
            (A.AccelerationAtMost (millimetresPerSecondSquared 2),Motion.AccelerationAtMost Motion.Extrusion (millimetresPerSecondSquared 2))]
    forM_ cases $ \(v,a,dt) -> do
        piece <- right (P.piece (seconds dt) (millimetresPerSecond v) (millimetresPerSecondSquared a) (seconds 0) P.Ineligible)
        phase <- right (Geometry.phase (seconds dt) (pure (millimetres 0))
            (IR.XYZE (millimetresPerSecond 0) (millimetresPerSecond 0) (millimetresPerSecond 0) (millimetresPerSecond v))
            (IR.XYZE (millimetresPerSecondSquared 0) (millimetresPerSecondSquared 0) (millimetresPerSecondSquared 0) (millimetresPerSecondSquared a)))
        let compiled = P.compile P.Symbolic P.Disabled (P.restExtended (millimetres 0) (piece :| []))
        forM_ pairs $ \(pressureConstraint,motionConstraint) -> do
            pressureLimits <- right (A.limits [pressureConstraint])
            motionLimits <- right (Motion.limits [motionConstraint])
            let actual = concatMap (A.checkPolynomial pressureLimits) (P.polynomials compiled)
                expected = Motion.checkPhase motionLimits M.Cartesian phase
            check "polynomial admission agrees with independent quadratic extrema" (null actual == null expected)
            mapM_ validateWitness actual
    putStrLn "pressure audit: 81 constraint/phase comparisons agree with independent quadratic extrema; all violating values replay exactly"
