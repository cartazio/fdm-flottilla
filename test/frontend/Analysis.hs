{-# LANGUAGE OverloadedStrings #-}
-- Whole-program interpretation retains source boundaries without device effects.
-- Author: Carter Schonwald
module Analysis (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Analysis qualified as A
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
success :: Report a -> IO a
success (Report _ result) = either (fail . show) pure result

run :: IO ()
run = do
    (_,shifted) <- success (G.run G.initial (G.interpretText "entry"
        "G1 X10 E3 F1200\nG92 X2\nSAVE_GCODE_STATE NAME=entry"))
    forM_ [G.initial,shifted] $ \entry ->
        forM_ ["", "G91\nG1 X2 F600\nM220 S50\nG1 Y3\nM400"
              ,"SAVE_GCODE_STATE NAME=a\nG91\nG1 X2 E1\nG92 E0\nRESTORE_GCODE_STATE NAME=a MOVE=1"
              ,"; no command\nG21\nM83\nM221 S105\nG1 E2\nG4 P50"
              ,"G1 X1 Q7\nG91 R2", "G1 X1 Q7\nRESTORE_GCODE_STATE NAME=missing"] $ \text -> do
            block@(G.Block commands) <- success (G.parseBlock "analysis.gcode" text)
            let analyzed = A.analyze entry block
            check "analysis erasure agrees with ordinary interpretation, including diagnostics"
                (((\a -> (A.program a,A.exit a)) <$> analyzed) == G.run entry (G.interpretBlock block))
            case analyzed of
                Report _ (Left _) -> pure ()
                Report _ (Right analysis) -> do
                    let steps = toList (A.steps analysis)
                    check "analysis retains its entry session and each source command"
                        (A.entry analysis == entry && map A.command steps == commands)
                    forM_ [0 .. length commands] $ \cut -> do
                        let (prefix,suffix) = splitAt cut commands
                            boundary = case reverse (take cut steps) of
                                [] -> A.entry analysis
                                step:_ -> A.after step
                        (_,expectedBoundary) <- success (G.run entry (G.interpretBlock (G.Block prefix)))
                        check "every boundary retains the complete frontend session"
                            (boundary == expectedBoundary)
                        (remaining,end) <- success (G.run boundary (G.interpretBlock (G.Block suffix)))
                        check "a retained boundary reproduces its suffix and final session"
                            (remaining == mconcat (map A.emitted (drop cut steps)) && end == A.exit analysis)
    modalBlock <- success (G.parseBlock "modal-only" "G91\nSAVE_GCODE_STATE NAME=a\nM220 S50")
    modal <- success (A.analyze shifted modalBlock)
    check "commands with no motion remain observable analysis steps"
        (length (A.steps modal) == 3 && A.program modal == IR.Program []
         && G.snapshot (A.exit modal) /= G.snapshot (A.entry modal))
    relativeBlock <- success (G.parseBlock "entry-dependent" "G1 X2")
    (_,relative) <- success (G.run shifted (G.interpretText "relative-entry" "G91"))
    absolutePlan <- success (A.analyze shifted relativeBlock)
    relativePlan <- success (A.analyze relative relativeBlock)
    check "identical source can have different motion under different recorded entry states"
        (A.program absolutePlan /= A.program relativePlan && A.entry absolutePlan /= A.entry relativePlan)
    putStrLn "analysis: interpretation erasure, source retention, every-boundary suffix replay and entry dependence passed"
