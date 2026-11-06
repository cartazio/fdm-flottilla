{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module PathLaws (run) where

import Fleetholm.Clock qualified as K
import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.Steps qualified as S
import CompileLaws qualified as Fixture
import Control.Monad (forM_, unless)
import Data.Text (Text)
import Data.Text qualified as Text
import Fleetholm.Diagnostic (Located (..))
import Fleetholm.IR qualified as IR

data Motor
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

compile :: Text -> IO C.Trace
compile source = do
    settings <- Fixture.settings E.Ready
    program <- Fixture.program source
    snd <$> Fixture.success (C.run settings IR.origin (C.emitProgram program))

lower :: P.Mode -> C.Trace -> IO P.Track
lower mode trace = case P.lower mode trace of P.Report _ result -> right result

run :: IO ()
run = do
    let examples = ["G1 X1 F600", "G1 X1 Y1 F600", "G1 X2 Y1 E.05 F600\nG4 P125\nM400\nG1 X1 Y2 E.1",
            "G1 E1 F60\nG1 E0", "G4 P0\nM400\nG4 P125", "G1 X.0078125 F60", ""]
        corpus = [Text.unwords ["G1 X" <> x, "Y" <> y, "E.001 F" <> feed]
            <> "\nG1 X0 Y0 E0\nG4 P10\nM400" |
            x <- [".125","1","20"], y <- [".25","2","30"], feed <- ["60","600","6000"]]
    traces <- traverse compile (examples ++ corpus)
    forM_ traces $ \source -> forM_ [P.IntegrateCoefficients,P.EndpointKnots] $ \mode -> do
        track <- lower mode source
        let phases = [phase | Located _ (P.Travel phase _) <- P.events track]
        check "every emitted event retains a source location"
            (all ((`elem` map location (C.events source)) . location) (P.events track))
        (lastPoint,lastTime) <- foldMTrack (P.initialPosition track,seconds 0) (P.events track)
        check "all positions join continuously and all time is accounted for"
            (lastPoint == P.finalPosition track && lastTime == P.duration track)
        forM_ phases $ \phase -> do
            check "exact phase endpoints are polynomial values"
                (P.sample phase (seconds 0) == Just (P.startsFrom phase)
                && P.sample phase (P.phaseDuration phase) == Just (P.endsAtPosition phase))
            check "positive emitted phase duration" (P.phaseDuration phase > seconds 0)
            check "sampling rejects time outside its local interval"
                (P.sample phase (seconds (-1)) == Nothing
                && P.sample phase (add (P.phaseDuration phase) (seconds 1)) == Nothing)
        whenNormalized mode $ do
            check "endpoint normalization preserves final requested coordinates"
                (P.finalPosition track == (millimetres . toRational <$> IR.coordinates (C.finalPosition source)))
            check "endpoint normalization preserves compiled timeline"
                (P.duration track == seconds (toRational (inSeconds (C.duration source))))
        check "completion barriers remain explicit"
            (length [() | Located _ (P.Barrier _) <- P.events track] == length [() | Located _ (C.AwaitCompletion _) <- C.events source])
    let differences = [() | source <- traces, P.Report warnings _ <- [P.lower P.IntegrateCoefficients source],
            Located _ (P.EndpointResidual residual) <- warnings, any (/= millimetres 0) residual]
    check "stored coefficient integration exposes actual endpoint residuals" (not (null differences))
    let residuals = [abs (fromRational (inMillimetres x)) :: Double |
            source <- traces, P.Report warnings _ <- [P.lower P.IntegrateCoefficients source],
            Located _ (P.EndpointResidual residual) <- warnings, x <- foldr (:) [] residual]
    putStrLn ("path: " ++ show (length traces) ++ " programs, maximum coefficient endpoint residual "
        ++ show (maximum (0:residuals)) ++ " mm (no tolerance used for exact endpoint checks)")
    pipeline
    putStrLn "path: coefficient/knot lowering bakeoff, exact endpoints/timeline, retained barriers and Cartesian/CoreXY actuator crossings passed"
  where
    whenNormalized P.EndpointKnots action = action
    whenNormalized P.IntegrateCoefficients _ = pure ()
    foldMTrack state [] = pure state
    foldMTrack (p,t) (Located _ event:rest) = case event of
        P.Travel phase _ -> do
            check "phase start is preceding endpoint" (P.startsFrom phase == p)
            foldMTrack (P.endsAtPosition phase,add t (P.phaseDuration phase)) rest
        P.Hold dt -> foldMTrack (p,add t dt) rest
        P.Barrier at -> do
            check "barrier offset equals elapsed duration" (at == t)
            foldMTrack (p,t) rest

pipeline :: IO ()
pipeline = do
    source <- compile "G1 X2 Y1 E.05 F600\nG4 P125\nM400"
    track <- lower P.EndpointKnots source
    coefficients <- lower P.IntegrateCoefficients source
    pitch <- right (S.pitch (millimetres (1/80)))
    precision <- right (S.precision (seconds (1/1000000000)))
    let origin = K.printTime (seconds 10)
        grid = S.grid pitch (millimetres 0) :: S.Grid Length Motor
    forM_ [track,coefficients] $ \selected ->
      forM_ [(M.Cartesian,[160,80,0,4]),(M.CoreXY,[240,80,0,4])] $ \(transform,counts) ->
        forM_ (zip [P.MotorA,P.MotorB,P.MotorZ,P.Extruder] counts) $ \(channel,count) -> do
            (events,cursor) <- right (P.steps transform channel precision grid (S.stepIndex 0) origin selected)
            check "actuator grid reaches expected step coordinate" (S.stepCount (S.index cursor) == count)
            check "holds advance print time without inventing pulses" (S.time cursor == K.after (P.duration selected) origin)
            let IR.XYZE x y z e = P.finalPosition selected
                expected = case (transform,channel) of
                    (M.Cartesian,P.MotorA) -> x
                    (M.Cartesian,P.MotorB) -> y
                    (M.CoreXY,P.MotorA) -> add x y
                    (M.CoreXY,P.MotorB) -> difference x y
                    (_,P.MotorZ) -> z
                    (_,P.Extruder) -> e
            check "actuator integration agrees with path projection" (S.position cursor == expected)
            check "all step events retain source provenance" (all ((`elem` map location (C.events source)) . location) events)
            check "step lowering preserves completion marker"
                (length [() | Located _ (P.Await _) <- events] == 1)
            let crossings = [crossing | Located _ (P.Cross crossing) <- events]
            check "monotone channels produce the expected pulse count" (length crossings == fromInteger count)
            forM_ crossings $ \crossing -> check "crossing certificates remain inside the program timeline"
                (S.earliest crossing >= origin && S.latest crossing <= S.time cursor)
    tangent <- lower P.EndpointKnots =<< compile "G1 X.0078125 F60"
    binaryPitch <- right (S.pitch (millimetres (1/64)))
    (touches,cursor) <- right (P.steps M.Cartesian P.MotorA precision (S.grid binaryPitch (millimetres 0) :: S.Grid Length Motor)
        (S.stepIndex 0) origin tangent)
    check "exact half-step endpoint is a touch, not a manufactured crossing"
        (null [() | Located _ (P.Cross _) <- touches] && S.stepCount (S.index cursor) == 0)
    reverseTrack <- lower P.EndpointKnots =<< compile "G1 X2 Y1 E.05 F600\nG1 X0 Y0 E0\nM400"
    (reversed,home) <- right (P.steps M.Cartesian P.MotorA precision grid (S.stepIndex 0) origin reverseTrack)
    check "reversal returns to original cell with both directions retained"
        (S.index home == S.stepIndex 0 && S.position home == millimetres 0
        && length [() | Located _ (P.Cross c) <- reversed, S.direction c == S.Forward] == 160
        && length [() | Located _ (P.Cross c) <- reversed, S.direction c == S.Backward] == 160)
    settings <- Fixture.settings E.Ready
    start <- maybe (fail "finite initial position rejected") pure (IR.position (IR.XYZE 10 10 0 0))
    program <- Fixture.program "G1 X11 Y10 Z0 E0 F600\nM400"
    (_,shifted) <- Fixture.success (C.run settings start (C.emitProgram program))
    shiftedTrack <- lower P.EndpointKnots shifted
    (shiftedEvents,shiftedCursor) <- right (P.steps M.Cartesian P.MotorA precision grid (S.stepIndex 800) origin shiftedTrack)
    check "initial coordinate and initial step cell are caller supplied"
        (S.index shiftedCursor == S.stepIndex 880 && S.position shiftedCursor == millimetres 11
        && length [() | Located _ (P.Cross _) <- shiftedEvents] == 80)
    check "inconsistent initial cell is rejected before lowering"
        (case P.steps M.Cartesian P.MotorA precision grid (S.stepIndex 0) origin shiftedTrack of
            Left S.OutsideInitialCell -> True
            _ -> False)
