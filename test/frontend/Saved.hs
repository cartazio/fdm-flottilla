{-# LANGUAGE OverloadedStrings #-}
-- Value-held checkpoints must share the existing dialect's restore semantics.
-- Author: Carter Schonwald
module Saved (run) where

import Control.Monad (forM_, unless)
import Data.Text (Text)
import Data.Void (Void)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
success :: Report a -> IO a
success (Report _ result) = either (fail . show) pure result
script :: G.Session -> Text -> IO (IR.Program Void,G.Session)
script state input = success (G.run state (G.interpretText "saved.gcode" input))
targets :: IR.Program Void -> [(IR.XYZE Double,Double)]
targets (IR.Program nodes) = [(IR.coordinates (IR.target move),IR.millimetersPerSecond (IR.speed move))
    | Located _ (IR.Move move) <- nodes]

run :: IO ()
run = do
    restorationLaws
    let before = "G1 X10 E5 F600\nM221 S200\nG92 X3"
        during = "G91\nG1 X2 E1\nM220 S50\nG92 X0"
        source = Span (Source "job-resume" 1) 1 1
    (_,original) <- script G.initial before
    let saved = G.capture original
    (_,changed) <- script original during
    (_,named) <- script G.initial (before <> "\nSAVE_GCODE_STATE NAME=private\n" <> during)
    speed <- maybe (fail "fixture speed") pure (IR.feedRate 5)
    forM_ [(G.KeepPosition,"MOVE=0"),(G.ReturnToSaved Nothing,"MOVE=1")
          ,(G.ReturnToSaved (Just speed),"MOVE=1 MOVE_SPEED=5")] $ \(policy,spelling) -> do
        (valueIR,valueState) <- success (G.run changed (G.restore source policy saved))
        (namedIR,namedState) <- script named ("RESTORE_GCODE_STATE NAME=private " <> spelling)
        check "value restoration agrees with named restoration"
            (targets valueIR == targets namedIR && G.snapshot valueState == G.snapshot namedState)
        check "restoration retains intervening extrusion"
            (let IR.XYZE _ _ _ e = G.machinePosition (G.snapshot valueState) in e == 7)
        check "restoration reinstates saved modal feed instead of return speed"
            (G.feedMillimetersPerSecond (G.snapshot valueState) == 10)
        let IR.Program nodes = valueIR
        check "generated return motion retains the caller's provenance" (all ((== source) . location) nodes)
    (_,overwritten) <- script changed "SAVE_GCODE_STATE NAME=private"
    (_,returned) <- success (G.run overwritten (G.restore source (G.ReturnToSaved (Just speed)) saved))
    check "a named save cannot overwrite the value-held checkpoint"
        (G.machinePosition (G.snapshot returned) == IR.XYZE 10 0 0 7)
    (namedReturn,_) <- script returned "RESTORE_GCODE_STATE NAME=private MOVE=1"
    check "value restoration does not roll back the named-save environment"
        (map fst (targets namedReturn) == [IR.XYZE 12 0 0 7])
    putStrLn "saved state: value/name agreement, modal restoration, extrusion continuity and namespace independence passed"

-- Independent observations of restoration, rather than comparison with another
-- entry point into the same implementation. Decimal factors exercise rounding;
-- the tolerance checks coordinate arithmetic, not physical positioning accuracy.
restorationLaws :: IO ()
restorationLaws = do
    speed <- maybe (fail "fixture speed") pure (IR.feedRate 5)
    let source = Span (Source "restore-laws" 1) 1 1
        near x y = abs (x-y) <= 1e-10
        xyz (IR.XYZE x y z _) = (x,y,z)
        eCoord (IR.XYZE _ _ _ e) = e
    forM_ [(mode,extrusion,factor,displacement)
          | mode <- ["G90", "G91"], extrusion <- ["M82", "M83"]
          , factor <- ["95", "100", "105"], displacement <- ["-1.25", "0", "2.75"]] $
        \(mode,extrusion,factor,displacement) -> do
          (_,savedSession) <- script G.initial
              ("G1 X10 Y20 Z3 E5 F600\nM221 S" <> factor
               <> "\nSET_GCODE_OFFSET X=1 E=0.5\nG92 X3 E2\n"
               <> mode <> "\n" <> extrusion)
          let saved = G.snapshot savedSession
              bookmark = G.capture savedSession
          (_,changed) <- script savedSession
              ("G91\nM83\nM221 S110\nG1 X2 Y-1 Z0.5 E" <> displacement
               <> " F1200\nM220 S50\nG92 E0\nSET_GCODE_OFFSET X=2 E=1")
          let current = G.machinePosition (G.snapshot changed)
          forM_ [G.KeepPosition,G.ReturnToSaved Nothing,G.ReturnToSaved (Just speed)] $ \policy -> do
              (emitted,restored) <- success (G.run changed (G.restore source policy bookmark))
              let actual = G.snapshot restored
                  expectedTargets = case policy of
                      G.KeepPosition -> []
                      G.ReturnToSaved override ->
                          let IR.XYZE x y z _ = G.machinePosition saved
                          in [(IR.XYZE x y z (eCoord current),
                               maybe (G.feedMillimetersPerSecond saved) IR.millimetersPerSecond override)]
              check "restore emits exactly the requested XYZ return" (targets emitted == expectedTargets)
              check "restored machine XYZ follows the selected motion policy"
                  (xyz (G.machinePosition actual) == case policy of
                      G.KeepPosition -> xyz current
                      G.ReturnToSaved _ -> xyz (G.machinePosition saved))
              check "restore preserves machine E and reinstates saved logical E"
                  (eCoord (G.machinePosition actual) == eCoord current
                   && near (eCoord (G.logicalPosition actual)) (eCoord (G.logicalPosition saved)))
              check "restore reinstates modal settings and XYZ origins"
                  (G.coordinateMode actual == G.coordinateMode saved
                   && G.absoluteExtrusion actual == G.absoluteExtrusion saved
                   && G.feedMillimetersPerSecond actual == G.feedMillimetersPerSecond saved
                   && G.feedOverride actual == G.feedOverride saved
                   && G.extrusionOverride actual == G.extrusionOverride saved
                   && G.homingPosition actual == G.homingPosition saved
                   && xyz (G.basePosition actual) == xyz (G.basePosition saved))
              (_,twice) <- success (G.run restored (G.restore source G.KeepPosition bookmark))
              check "reapplying saved modal state is observationally idempotent"
                  (G.snapshot twice == actual)
