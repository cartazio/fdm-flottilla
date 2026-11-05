{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Void (Void, absurd)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (Handle, IOMode (ReadMode), hIsEOF, stdin, stderr, withFile)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["--help"] -> usage
        "klipper" : rest -> do
            let keepGoing = "--keep-going" `elem` rest
                paths = filter (/= "--keep-going") rest
            case paths of
                [] -> process keepGoing "<stdin>" stdin
                ["-"] -> process keepGoing "<stdin>" stdin
                [path] -> withFile path ReadMode (process keepGoing path)
                _ -> usage >> exitFailure
        _ -> usage >> exitFailure

usage :: IO ()
usage = putStrLn $ unlines
    [ "fleetholm klipper [FILE|-] [--keep-going]"
    , "Interpret the experimental Klipper-dialect subset into shared IR (JSON lines)."
    , "Omit FILE to read stdin. Diagnostics go to stderr. No hardware is accessed."
    , "By default, stop on the first failed line; --keep-going resumes from the last accepted session."
    , "Supported: G0 G1 G4 G20(rejected) G21 G90 G91 G92 M82 M83 M220 M221 M400."
    , "Extended: SAVE_GCODE_STATE RESTORE_GCODE_STATE SET_GCODE_OFFSET."
    ]

process :: Bool -> FilePath -> Handle -> IO ()
process keepGoing name handle = go 1 G.initial False
  where
    finish state failed = do
        T.putStrLn (renderState (G.snapshot state))
        when failed exitFailure
    go number state failed = do
        done <- hIsEOF handle
        if done then finish state failed else do
            input <- T.hGetLine handle
            let result = G.run state (G.interpretLine (Source name number) input)
            forM_ (reportDiagnostics result) (T.hPutStrLn stderr . renderDiagnostic)
            case result of
                Report _ (Right (program, next)) -> do
                    forM_ (renderProgram program) T.putStrLn
                    go (number + 1) next failed
                Report _ (Left _) | keepGoing -> go (number + 1) state True
                                 | otherwise -> finish state True

renderDiagnostic :: Diagnostic -> Text
renderDiagnostic d =
    let span' = diagnosticSpan d
        origin' = source span'
    in T.pack (sourceName origin') <> ":" <> shown (sourceLine origin') <> ":"
        <> shown (startColumn span') <> ": " <> shown (severity d) <> " ["
        <> diagnosticCode d <> "] " <> diagnosticMessage d

shown :: Show a => a -> Text
shown = T.pack . show

vector :: IR.XYZE Double -> Text
vector (IR.XYZE x y z e) = "[" <> T.intercalate "," (map shown [x,y,z,e]) <> "]"

renderProgram :: IR.Program Void -> [Text]
renderProgram (IR.Program nodes) = map (render . locatedValue) nodes
  where
    render (IR.Move motion) = "{\"kind\":\"move\",\"target\":"
        <> vector (IR.coordinates (IR.target motion)) <> ",\"speed\":"
        <> shown (IR.millimetersPerSecond (IR.speed motion)) <> "}"
    render (IR.Dwell delay) = "{\"kind\":\"dwell\",\"seconds\":" <> shown (IR.seconds delay) <> "}"
    render IR.Barrier = "{\"kind\":\"barrier\"}"
    render (IR.Embedded impossible) = absurd impossible

renderState :: G.Snapshot -> Text
renderState state = "{\"kind\":\"state\",\"machine\":" <> vector (G.machinePosition state)
    <> ",\"logical\":" <> vector (G.logicalPosition state)
    <> ",\"base\":" <> vector (G.basePosition state)
    <> ",\"homing\":" <> vector (G.homingPosition state)
    <> ",\"absolute\":" <> boolean (G.coordinateMode state == G.Absolute)
    <> ",\"absolute_extrusion\":" <> boolean (G.absoluteExtrusion state)
    <> ",\"speed\":" <> shown (G.feedMillimetersPerSecond state)
    <> ",\"feed_override\":" <> shown (G.feedOverride state)
    <> ",\"extrusion_override\":" <> shown (G.extrusionOverride state) <> "}"
  where
    boolean True = "true"
    boolean False = "false"
