{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module CompileLaws (run, settings, program, success) where

import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Trajectory qualified as T
import Control.Monad (forM_, unless)
import Data.Text (Text)
import Data.Text.IO qualified as Text
import Data.Void (Void)
import Fleetholm.Diagnostic (Located (..), Report (..), Source (..), Span (..))
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR
import MachineLaws qualified

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

settings :: E.Permission -> IO C.Settings
settings = settingsWith (Machine.establish [Machine.X,Machine.Y,Machine.Z] Machine.unknown)

settingsWith :: Machine.Knowledge -> E.Permission -> IO C.Settings
settingsWith knowledge permission = do
    extruder <- right (E.policy (E.Spec (millimetres 0.4) (squareMillimetres 2.4)
        (squareMillimetres 0.6) (millimetresPerSecond 20)
        (millimetresPerSecondSquared 200) (millimetres 50) (millimetresPerSecond 1)))
    model <- MachineLaws.machine Machine.Cartesian
    right (C.settings (C.SettingsSpec (millimetresPerSecond 300)
        (millimetresPerSecondSquared 1000) (millimetres 0.1) 0.5 extruder permission
        model knowledge))

program :: Text -> IO (IR.Program Void)
program = programFrom "compile.gcode"

programFrom :: FilePath -> Text -> IO (IR.Program Void)
programFrom name input = case G.run G.initial (G.interpretText name input) of
    Report [] result -> fst <$> right result
    _ -> fail "unexpected frontend diagnostics"

success :: C.Compilation a -> IO a
success (C.Compilation _ result) = right result

-- Compare observable event contents rather than the compiler's internal state.
observe :: C.Trace -> [(String,Double,Double,Maybe (IR.XYZE Double),Maybe (IR.XYZE Double))]
observe trace = map event (C.events trace)
  where
    offset = inSeconds . C.offsetTime
    event (Located _ value) = case value of
        C.Motion move -> ("motion",offset (C.startsAt move),offset (C.endsAt move),
            Just (IR.coordinates (C.startsFrom move)),Just (IR.coordinates (C.endsAtPosition move)))
        C.Hold start duration -> ("hold",offset start,inSeconds duration,Nothing,Nothing)
        C.AwaitCompletion point -> ("await",offset point,0,Nothing,Nothing)

run :: IO ()
run = do
    config <- settings E.Ready
    input@(IR.Program nodes) <- Text.readFile "examples/mixed-timeline.gcode" >>= programFrom "examples/mixed-timeline.gcode"
    (_,trace) <- success (C.run config IR.origin (C.emitProgram input))
    check "timeline retains distinct dwell and wait events"
        (map (\(kind,_,_,_,_) -> kind) (observe trace) == ["motion","motion","hold","motion","await","motion","motion"])
    check "compiler cursor follows the full XYZE path"
        (IR.coordinates (C.finalPosition trace) == IR.XYZE 30 0 0 4)
    check "emission retains the source location of each input statement"
        (map location (C.events trace) == map location nodes)
    let moves = [move | Located _ (C.Motion move) <- C.events trace]
    forM_ moves $ \move -> do
        check "scheduled motion has positive duration" (C.endsAt move > C.startsAt move)
        check "projected endpoints preserve source positions"
            (C.samplePosition move (seconds 0) == Just (C.startsFrom move)
                && C.samplePosition move (T.totalTime (C.profile move)) == Just (C.endsAtPosition move))
    case map locatedValue (C.events trace) of
        [C.Motion first,C.Motion second,C.Hold holdStart delay,C.Motion third,C.AwaitCompletion waiting,C.Motion fourth,C.Motion fifth] -> do
            let speedAt move t = T.pathSpeed <$> T.sample (C.profile move) t
                entry move = speedAt move (seconds 0)
                exit move = speedAt move (T.totalTime (C.profile move))
            check "adjacent spatial moves keep their shared nonzero velocity"
                (exit first == entry second && maybe False (> millimetresPerSecond 0) (exit first))
            check "dwell and explicit wait close the preceding motion at rest"
                (exit second == Just (millimetresPerSecond 0) && entry third == Just (millimetresPerSecond 0)
                    && exit third == Just (millimetresPerSecond 0) && entry fourth == Just (millimetresPerSecond 0))
            check "dwell advances the timeline by its requested duration"
                (C.endsAt second == holdStart && delay == seconds 0.25
                    && C.offsetTime (C.startsAt third) == add (C.offsetTime holdStart) delay)
            check "completion barrier adds no invented elapsed time"
                (C.endsAt third == waiting && C.startsAt fourth == waiting)
            check "timeline duration ends at the final scheduled motion" (C.duration trace == C.offsetTime (C.endsAt fifth))
        _ -> fail "unexpected event ordering"
    forM_ [0..length nodes] $ \cut -> do
        let (left,rightNodes) = splitAt cut nodes
        (_,splitTrace) <- success (C.run config IR.origin (C.emitProgram (IR.Program left) >> C.emitProgram (IR.Program rightNodes)))
        check "library fragment composition adds no implicit planning boundary" (observe splitTrace == observe trace)
    empty <- success (C.run config IR.origin (pure ()))
    check "empty compilation has no invented time or events" (null (C.events (snd empty)) && C.duration (snd empty) == seconds 0)
    stationary <- program "G1 X0 Y0 Z0 E0\nG1 X1 F60"
    (_,stationaryTrace) <- success (C.run config IR.origin (C.emitProgram stationary))
    check "zero-displacement source move creates no zero-duration trajectory" (length (C.events stationaryTrace) == 1)
    controls <- program "G4 P0\nM400\nG4 P125\nM400"
    (_,controlTrace) <- success (C.run config IR.origin (C.emitProgram controls))
    check "empty and zero-duration control boundaries remain observable"
        (map (\(kind,_,_,_,_) -> kind) (observe controlTrace) == ["hold","await","hold","await"]
            && C.duration controlTrace == seconds 0.125)
    diagonal <- program "G1 X3 Y4 Z12 E.65 F600"
    (_,diagonalTrace) <- success (C.run config IR.origin (C.emitProgram diagonal))
    case C.events diagonalTrace of
        [Located _ (C.Motion move)] -> forM_ [0.1,0.3,0.5,0.7,0.9] $ \fraction -> do
            let local = scale fraction (T.totalTime (C.profile move))
            scalar <- maybe (fail "missing scalar sample") pure (T.sample (C.profile move) local)
            projected <- maybe (fail "missing projected sample") pure (C.samplePosition move local)
            let expected = (* (inMillimetres (T.pathDistance scalar)/13)) <$> IR.XYZE 3 4 12 0.65
                differences = (-) <$> IR.coordinates projected <*> expected
            check "interior 3D and process-axis projection shares the scalar parameter" (all ((< 1e-12) . abs) differences)
        _ -> fail "unexpected diagonal event stream"
    nativeTarget <- maybe (fail "native target") pure (IR.position (IR.XYZE 2 0 0 0))
    nativeFeed <- maybe (fail "native feed") pure (IR.feedRate 5)
    let nativeLocation = Span (Source "native.hs" 1) 1 2
    (observedCursor,nativeTrace) <- success (C.run config IR.origin $ do
        C.emit (Located nativeLocation (IR.Move (IR.Motion nativeTarget nativeFeed)))
        C.position)
    check "ordinary Haskell clients observe the tentative cursor without G-code"
        (observedCursor == nativeTarget && C.finalPosition nativeTrace == nativeTarget)
    bad <- program "M83\nG1 X.01 E.05\nG4 P100\nG1 X10 E10\n"
    check "tentative compilation retains notices but exposes no partial trace on failure" $
        case C.run config IR.origin (C.emitProgram bad) of
            C.Compilation notices (Left _) -> any (\(Located _ n) -> n == C.ExtrusionNotice E.SmallDepositException) notices
            _ -> False
    cold <- settings E.Cold
    coldInput <- program "G1 E1"
    check "compiler requires explicit extrusion permission" $
        case C.run cold IR.origin (C.emitProgram coldInput) of
            C.Compilation _ (Left _) -> True
            _ -> False
    unknownCold <- settingsWith Machine.unknown E.Cold
    independent <- program "G1 X.01 E.05"
    check "independent machine and extrusion failures accumulate while notices survive" $
        case C.run unknownCold IR.origin (C.emitProgram independent) of
            C.Compilation notices (Left problems) ->
                any (\(Located _ p) -> p == C.MachineFailure (Machine.MustReference Machine.X)) problems
                    && length problems == 2 && any (\(Located _ n) -> n == C.ExtrusionNotice E.SmallDepositException) notices
            _ -> False
    outside <- program "G1 X236"
    check "compiler cannot schedule a moving axis beyond its configured destination range" $
        case C.run config IR.origin (C.emitProgram outside) of
            C.Compilation _ (Left problems) -> any (\(Located _ p) -> p == C.MachineFailure (Machine.OutsideBounds Machine.X)) problems
            _ -> False
    vertical <- program "G1 Z10 F6000"
    (_,verticalTrace) <- success (C.run config IR.origin (C.emitProgram vertical))
    case C.events verticalTrace of
        [Located _ (C.Motion move)] -> do
            let timed = C.profile move
            middle <- maybe (fail "vertical midpoint") pure (T.sample timed (scale 0.5 (T.totalTime timed)))
            check "machine Z limits constrain emitted timed motion"
                (T.pathSpeed middle <= millimetresPerSecond 5 && abs (inSeconds (T.totalTime timed)-2.05) < 1e-12)
        _ -> fail "unexpected vertical trace"
    putStrLn "compile: embeddable newtyped computation, motion/dwell/wait timeline, fragment partition invariance, projection and tentative failure passed"
    putStrLn ("compile: mixed-timeline.gcode events (kind,start seconds,end seconds or hold duration,start XYZE,end XYZE)=" ++ show (observe trace))
