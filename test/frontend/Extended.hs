{-# LANGUAGE OverloadedStrings #-}
module Extended (run) where

import Control.Monad (unless)
import Data.Text (Text)
import Data.Void (Void)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

script :: Text -> IO (IR.Program Void, G.Session)
script text = case G.run G.initial (G.interpretText "extended.gcode" text) of
    Report _ (Right result) -> pure result
    result -> fail (show (reportDiagnostics result))

targets :: IR.Program Void -> [(IR.XYZE Double, Double)]
targets (IR.Program nodes) =
    [(IR.coordinates (IR.target motion), IR.millimetersPerSecond (IR.speed motion))
    | Located _ (IR.Move motion) <- nodes]

fails :: Text -> Bool
fails input = case G.run G.initial (G.interpretText "bad-extended" input) of
    Report _ (Left _) -> True
    _ -> False

run :: IO ()
run = do
    (restored, _) <- script $ "G1X10E5F600\nSAVE_GCODE_STATE NAME=\"Two words\"\n"
        <> "G91\nG1X2E1\nRESTORE_GCODE_STATE NAME='Two words'\nG1X20E7"
    check "restore retains intervening extrusion without repositioning"
        (targets restored == [(IR.XYZE 10 0 0 5,10),(IR.XYZE 12 0 0 6,10),(IR.XYZE 20 0 0 8,10)])
    (repositioned, _) <- script $ "G1X10E5F600\nSAVE_GCODE_STATE\nG91\nG1X2E1\n"
        <> "RESTORE_GCODE_STATE MOVE=1 MOVE_SPEED=5\nG1X11E6"
    check "restore repositions XYZ, keeps E, and does not replace modal feed"
        (targets repositioned == [(IR.XYZE 10 0 0 5,10),(IR.XYZE 12 0 0 6,10),
            (IR.XYZE 10 0 0 6,5),(IR.XYZE 11 0 0 7,10)])
    (offset, _) <- script $ "G1X10E5\nSET_GCODE_OFFSET X=2 E=1\nG1X0E0\n"
        <> "SET_GCODE_OFFSET X_ADJUST=3 E_ADJUST=-1 MOVE=1 MOVE_SPEED=7"
    check "offset adjustment tracks homing offset separately from logical origin"
        (targets offset == [(IR.XYZE 10 0 0 5,25),(IR.XYZE 2 0 0 1,25),(IR.XYZE 5 0 0 0,7)])
    (priority, _) <- script "SET_GCODE_OFFSET X=4 X_ADJUST=ignored\nG1X0"
    check "explicit offset takes precedence over adjustment" (targets priority == [(IR.XYZE 4 0 0 0,25)])
    (quoted, _) <- script $ "SAVE_GCODE_STATE NAME=pre\" two \"post # comment\n"
        <> "G1X5\nRESTORE_GCODE_STATE NAME='pre two post' MOVE=1"
    check "concatenated quoted word segments preserve name case and spaces"
        (map fst (targets quoted) == [IR.XYZE 5 0 0 0,IR.XYZE 0 0 0 0])
    (_, _) <- script "SAVE_GCODE_STATE NAME=\"semi;hash#inside\"\nRESTORE_GCODE_STATE NAME='semi;hash#inside'"
    (_, _) <- script "SAVE_GCODE_STATE NAME=\"\"\nRESTORE_GCODE_STATE NAME=''"
    (_, _) <- script "SAVE_GCODE_STATE NAME=escaped\\ name\nRESTORE_GCODE_STATE NAME='escaped name'"
    (_, _) <- script "SAVE_GCODE_STATE NAME=\"slash\\q\"\nRESTORE_GCODE_STATE NAME='slash\\q'"
    (_, _) <- script "N1 SAVE_GCODE_STATE NAME=Case*42\nN2 RESTORE_GCODE_STATE NAME=Case*43"
    (_, _) <- script "SAVE_GCODE_STATE NAME=First NAME=Second\nRESTORE_GCODE_STATE NAME=Second"
    (exponential, _) <- script "SET_GCODE_OFFSET X=1e-3\nG1X0"
    check "extended numeric values can contain exponent notation"
        (targets exponential == [(IR.XYZE 0.001 0 0 0,25)])
    check "saved names remain case-sensitive"
        (fails "SAVE_GCODE_STATE NAME=Case\nRESTORE_GCODE_STATE NAME=case")
    check "unknown state is diagnosed" (fails "RESTORE_GCODE_STATE NAME=missing")
    check "unclosed quotes are diagnosed" (fails "SAVE_GCODE_STATE NAME='unterminated")
    check "dangling escape is diagnosed" (fails "SAVE_GCODE_STATE NAME=dangling\\")
    check "MOVE requires integer spelling" (fails "SET_GCODE_OFFSET X=1 MOVE=1.0")
    let malformed = G.run G.initial (G.interpretText "bad" "SET_GCODE_OFFSET X=bad Y=bad MOVE=1 MOVE_SPEED=0")
    check "independent extended numeric failures accumulate"
        (length [d | d <- reportDiagnostics malformed, severity d == Error] == 3)
    (_, _) <- script "SAVE_GCODE_STATE\nRESTORE_GCODE_STATE MOVE=0 MOVE_SPEED=ignored"
    putStrLn "extended: quoted parameters, offsets, state restoration, extrusion continuity and diagnostics passed"
