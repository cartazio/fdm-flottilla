{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (unless)
import Data.Text (Text)
import Data.Void (Void)
import Extended qualified
import Prepared qualified
import Saved qualified
import Analysis qualified
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

success :: Report a -> IO a
success (Report _ (Right value)) = pure value
success result = fail (show (reportDiagnostics result))

script :: Text -> IO (IR.Program Void, G.Session)
script source = success (G.run G.initial (G.interpretText "test.gcode" source))

targets :: IR.Program Void -> [(IR.XYZE Double, Double)]
targets (IR.Program nodes) =
    [(IR.coordinates (IR.target motion), IR.millimetersPerSecond (IR.speed motion))
    | Located _ (IR.Move motion) <- nodes]

main :: IO ()
main = do
    Prepared.run
    Extended.run
    Saved.run
    Analysis.run
    (moves, _) <- script "g1x10y20f600 ; comment\nG91\nG1X-2E1\nG90\nG1X0E2"
    check "compact syntax, case, modal motion, feed conversion"
        (targets moves == [(IR.XYZE 10 20 0 0,10),(IR.XYZE 8 20 0 1,10),(IR.XYZE 0 20 0 2,10)])
    (extrusion, _) <- script "G91\nM82\nG1E1\nG1E1\nG90\nM83\nG1E1\nG1E1"
    check "M82 does not override relative coordinate mode"
        (map (\(IR.XYZE _ _ _ e, _) -> e) (targets extrusion) == [1,2,3,4])
    (origin, _) <- script "G1X10E5\nG92X0E0\nG1X2E2\nG92\nG1X1E1"
    check "G92 changes frontend origin without movement"
        (map fst (targets origin) == [IR.XYZE 10 0 0 5,IR.XYZE 12 0 0 7,IR.XYZE 13 0 0 8])
    (scaled, _) <- script "G1X10E10F600\nM220S50\nM221S200\nG1X20E11"
    check "speed and extrusion overrides preserve logical E origin"
        (targets scaled == [(IR.XYZE 10 0 0 10,10),(IR.XYZE 20 0 0 12,5)])
    (numbers, _) <- script "N7 G1X+.5Y1.Z-0.25F60*42\r\n"
    check "line numbers, checksums and decimal spellings"
        (targets numbers == [(IR.XYZE 0.5 1 (-0.25) 0,1)])
    let duplicate = G.run G.initial (G.interpretText "duplicate.gcode" "G1X1X2")
    (lastWins, _) <- success duplicate
    check "duplicate words follow last-wins semantics with a warning"
        (targets lastWins == [(IR.XYZE 2 0 0 0,25)] && not (null (reportWarnings duplicate)))
    let bad = G.run G.initial (G.interpretText "bad.gcode" "G1X--1Y1.2.3F0")
    check "independent numeric errors accumulate"
        (length [d | d <- reportDiagnostics bad, severity d == Error] == 3)
    check "diagnostics include source locations"
        (all ((== "bad.gcode") . sourceName . source . diagnosticSpan) (reportDiagnostics bad))
    check "unsupported inches diagnosed" (isFailure (G.run G.initial (G.interpretText "units" "G20")))
    check "unsupported command diagnosed" (isFailure (G.run G.initial (G.interpretText "unknown" "G28")))
    check "command spelling is not silently normalized across dialects"
        (isFailure (G.run G.initial (G.interpretText "spelling" "G 1X2")))
    let warningThenError = G.run G.initial (G.interpretText "warn" "G1X--1Q3")
    check "unused-word warning survives a numeric error"
        (not (null (reportWarnings warningThenError)) && isFailure warningThenError)
    (timing, _) <- script "G4P250\nM400"
    check "dwell and fence are shared IR operations"
        (case timing of
            IR.Program [Located _ (IR.Dwell d),Located _ IR.Barrier] -> IR.seconds d == 0.25
            _ -> False)
    (_, start) <- script "G1X10"
    check "failed invocation returns no tentative state"
        (isFailure (G.run start (G.interpretText "failure" "G1X20F-1")))
    (after, _) <- success (G.run start (G.interpretText "next" "G91\nG1X1"))
    check "caller can resume from last accepted session" (map fst (targets after) == [IR.XYZE 11 0 0 0])
    block <- success (G.parseBlock "embedded" "G91\nG1X2")
    p <- maybe (fail "position") pure (IR.position (IR.XYZE 7 0 0 0))
    v <- maybe (fail "speed") pure (IR.feedRate 5)
    let here = Span (Source "mixed" 1) 1 1
        mixed = IR.Program [Located here (IR.Move (IR.Motion p v)),Located here (IR.Embedded block)]
    (lowered, _) <- success (G.run G.initial (G.lower mixed))
    check "native IR and embedded G-code share the current position"
        (map fst (targets lowered) == [IR.XYZE 7 0 0 0,IR.XYZE 9 0 0 0])
    check "native IR does not change G-code modal feed"
        (map snd (targets lowered) == [5,25])
    (a, stateA) <- script "G1X3\nG91"
    (b, stateB) <- success (G.run stateA (G.interpretText "part2" "G1X4"))
    (whole, stateWhole) <- script "G1X3\nG91\nG1X4"
    check "incremental elaboration preserves motion and session"
        (targets a ++ targets b == targets whole && G.snapshot stateB == G.snapshot stateWhole)
    check "nonfinite native numbers rejected"
        (IR.position (IR.XYZE (1/0) 0 0 0) == Nothing && IR.feedRate (0/0) == Nothing)
    (pathA, _) <- script "G1X10F600"
    (pathB, _) <- script "G1X10F1200\nG4P500\nM400"
    check "geometry intentionally erases speed dwell and synchronization"
        (IR.geometry IR.origin pathA == IR.geometry IR.origin pathB && targets pathA /= targets pathB)
    check "negative dwell rejected" (isFailure (G.run G.initial (G.interpretText "dwell" "G4P-1")))
    check "finite input whose arithmetic overflows is diagnosed"
        (isFailure (G.run G.initial (G.interpretText "overflow"
            ("M221S" <> "1" <> mconcat (replicate 300 "0") <> "\nG1E" <> "1" <> mconcat (replicate 300 "0")))))
    putStrLn "gcode: parser, modal/extrusion state, diagnostics, shared IR embedding and incremental composition passed"

isFailure :: Report a -> Bool
isFailure (Report _ (Left _)) = True
isFailure _ = False
