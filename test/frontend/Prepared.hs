{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Prepared (run) where

import Control.Monad (forM_, unless)
import Data.Text (Text)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

success :: Report a -> IO a
success (Report _ (Right value)) = pure value
success result = fail (show (reportDiagnostics result))

parse :: Text -> IO G.Block
parse = success . G.parseBlock "prepared.gcode"

run :: IO ()
run = do
    -- Traditional syntax splits at letters: use punctuation for malformed
    -- numeric tokens so this test addresses decoding rather than tokenization.
    invalid <- parse "G1X--1F0Q7\nG4P-1R8\nG20"
    let rejected = G.prepareBlock invalid
    check "preparation collects errors across commands without a session"
        (map diagnosticCode (filter ((== Error) . severity) (reportDiagnostics rejected))
            == ["invalid-number", "invalid-number", "invalid-number", "unsupported-units"])
    check "preparation retains independent warnings on failure"
        (map (sourceLine . source . diagnosticSpan) (reportWarnings rejected) == [1,2])
    forM_ [ "G91\nG1X2F600\nG92E0\nM83\nG1E1"
          , "SAVE_GCODE_STATE NAME=a\nG91\nG1X2\nRESTORE_GCODE_STATE NAME=a MOVE=1"
          , "SET_GCODE_OFFSET X=2 X_ADJUST=ignored MOVE=0 MOVE_SPEED=ignored\nG1X0"
          , "M220S50\nM221S200\nG1E3\nG4P20\nM400"
          ] $ \sourceText -> do
        block <- parse sourceText
        prepared <- success (G.prepareBlock block)
        (_, shifted) <- success (G.run G.initial (G.interpretText "entry" "G1X10E3F1200\nG92X2"))
        forM_ [G.initial, shifted] $ \entry ->
            check "preparation preserves execution for each supplied entry session"
                (G.run entry (G.interpretPrepared prepared) == G.run entry (G.interpretBlock block))
    warningBlock <- parse "G1X1Q7\nG91R2"
    let preparation = G.prepareBlock warningBlock
    preparedWarnings <- success preparation
    let executed = G.run G.initial (G.interpretPrepared preparedWarnings)
    check "preparation reports warnings once; repeated execution does not replay them"
        (length (reportWarnings preparation) == 2 && null (reportWarnings executed))
    unknown <- parse "RESTORE_GCODE_STATE NAME=later"
    preparedUnknown <- success (G.prepareBlock unknown)
    check "saved-state lookup remains an execution-time obligation"
        (map diagnosticCode (reportDiagnostics (G.run G.initial (G.interpretPrepared preparedUnknown)))
            == ["unknown-state"])
    (_, withName) <- success (G.run G.initial (G.interpretText "setup" "SAVE_GCODE_STATE NAME=later"))
    _ <- success (G.run withName (G.interpretPrepared preparedUnknown))
    differentPhases <- parse "RESTORE_GCODE_STATE NAME=missing\nG1F0Q2"
    check "preparation can diagnose a later command without resolving earlier state"
        (map diagnosticCode (reportDiagnostics (G.prepareBlock differentPhases))
            == ["unused-word", "invalid-number"])
    check "incremental interpreter retains execution-order failure behavior"
        (map diagnosticCode (reportDiagnostics (G.run G.initial (G.interpretBlock differentPhases)))
            == ["unknown-state"])
    suppressed <- parse "SET_GCODE_OFFSET X=2 X_ADJUST=bad MOVE=0 MOVE_SPEED=bad"
    _ <- success (G.prepareBlock suppressed)
    empty <- parse ""
    preparedEmpty <- success (G.prepareBlock empty)
    check "empty preparation preserves the session"
        (G.run G.initial (G.interpretPrepared preparedEmpty) == G.run G.initial (pure mempty))
    (G.Block commands) <- parse "G91\nG1X2\nG92E0\nM83\nG1E1\nM400"
    whole <- success (G.prepareBlock (G.Block commands))
    forM_ [0 .. length commands] $ \cut -> do
        let (prefix, suffix) = splitAt cut commands
        left <- success (G.prepareBlock (G.Block prefix))
        right <- success (G.prepareBlock (G.Block suffix))
        check "prepared fragments compose through the implementation monad"
            (G.run G.initial ((<>) <$> G.interpretPrepared left <*> G.interpretPrepared right)
                == G.run G.initial (G.interpretPrepared whole))
    putStrLn "prepared: independent validation, reusable state-dependent execution, and single-delivery warnings passed"
