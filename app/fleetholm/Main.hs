{-# LANGUAGE OverloadedStrings #-}
module Main (main) where

import Control.Monad (forM_, when)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.ByteString qualified as B
import Data.Void (Void, absurd)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics (inSeconds, inMillimetres, inMillimetresPerSecond, inMillimetresPerSecondSquared)
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Audit qualified as Audit
import Fleetholm.Motion.Schedule qualified as Schedule
import Fleetholm.Motion.Steps qualified as Steps
import Numeric (showHex)
import MotionDiagnostics qualified
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (Handle, IOMode (ReadMode), hIsEOF, stdin, stderr, withFile)

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["--help"] -> usage
        ["compile-demo",path] -> do
            input <- if path == "-" then T.getContents else T.readFile path
            compileDemo False path input
        ["compile-demo","--compensated",path] -> do
            input <- if path == "-" then T.getContents else T.readFile path
            compileDemo True path input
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
    , "fleetholm compile-demo [--compensated] FILE|-"
    , "compile-demo emits an offline command listing for a synthetic Cartesian profile."
    , "--compensated adds synthetic X shaping and pressure smoothing on a shared drained timeline."
    , "Interpret the experimental Klipper-dialect subset into shared IR (JSON lines)."
    , "Omit FILE to read stdin. Diagnostics go to stderr. No hardware is accessed."
    , "By default, stop on the first failed line; --keep-going resumes from the last accepted session."
    , "Supported: G0 G1 G4 G20(rejected) G21 G90 G91 G92 M82 M83 M220 M221 M400."
    , "Extended: SAVE_GCODE_STATE RESTORE_GCODE_STATE SET_GCODE_OFFSET."
    ]

compileDemo :: Bool -> FilePath -> Text -> IO ()
compileDemo compensated name input = do
    profile <- either die pure Sim.cartesian
    let Host.Report notices result = Host.gcode (Sim.planner profile) Path.EndpointKnots name input
    forM_ notices (T.hPutStrLn stderr . renderNotice)
    (plan,_) <- either (die . show) pure result
    compileChannel <- if compensated then do
        (transforms,extrusionLimits) <- either die pure Sim.compensation
        let Schedule.Report warnings scheduled = Host.schedule transforms Audit.WarnVelocityJumps mempty extrusionLimits plan
        forM_ warnings (T.hPutStrLn stderr . MotionDiagnostics.notice)
        compiled <- either (\problems -> mapM_ (T.hPutStrLn stderr . MotionDiagnostics.problem) problems >> exitFailure) pure scheduled
        pure (\channel -> Host.scheduledChannel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) compiled)
      else pure (\channel -> Host.channel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) plan)
    -- Compile all channels before writing any command output.
    outputs <- either (die . show) pure $ traverse (\(label,channel,oid) -> do
        output <- compileChannel channel
        pure (label,oid,output))
        [("A",Path.MotorA,0),("B",Path.MotorB,1),("Z",Path.MotorZ,2),("E",Path.Extruder,3)]
    putStrLn $ "profile synthetic-cartesian " ++ (if compensated then "compensated" else "nominal") ++ " 1000000-Hz 80-steps-per-mm"
    forM_ outputs $ \(label,oid,output) -> do
        forM_ (Host.instructions output) $ \instruction -> case instruction of
            Host.Device command -> putStrLn $ unwords ["command",label,show oid,
                concatMap hex (B.unpack (Command.encode Wire.NativeBits (Sim.tags profile) (Command.objectId oid) command))]
            Host.WaitUntil (Located _ time) -> putStrLn $ unwords
                ["wait",label,show (inSeconds (Clock.timeCoordinate time))]
        putStrLn $ unwords ["end",label,show (inSeconds (Clock.timeCoordinate (Steps.time (Host.finalCursor output))))]
  where
    die message = T.hPutStrLn stderr (T.pack message) >> exitFailure
    hex byte = let digits = showHex byte "" in replicate (2-length digits) '0' ++ digits

renderNotice :: Host.Notice -> Text
renderNotice notice = case notice of
    Host.FrontendNotice d -> renderDiagnostic d
    Host.PlanningNotice (Located loc value) -> at loc (shown value)
    Host.PathNotice (Located loc value) -> at loc $ case value of
        Path.EndpointResidual delta -> "endpoint residual " <> lengths delta
        Path.TimelineResidual delta -> "timeline residual " <> scalar (inSeconds delta) <> " s"
        Path.DurationChange delta -> "phase duration adjustment " <> scalar (inSeconds delta) <> " s"
        Path.VelocityChange delta -> "phase velocity adjustment " <> vector (fromRational . inMillimetresPerSecond <$> delta) <> " mm/s"
        Path.AccelerationChange delta -> "phase acceleration adjustment " <> vector (fromRational . inMillimetresPerSecondSquared <$> delta) <> " mm/s^2"
  where
    at loc message = T.pack (sourceName (source loc)) <> ":" <> shown (sourceLine (source loc)) <> ": " <> message
    lengths delta = vector (fromRational . inMillimetres <$> delta) <> " mm"
    scalar value = shown (fromRational value :: Double)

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
