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
import Fleetholm.Host.Klipper.Program qualified as Program
import Fleetholm.Host.Configuration qualified as Config
import Fleetholm.Host.Configuration.File qualified as ConfigFile
import Fleetholm.Host.Configuration.Shaper qualified as ConfigShaper
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics (millimetres, inSeconds, inMillimetres, inMillimetresPerSecond, inMillimetresPerSecondSquared)
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Extrusion qualified as Extrusion
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Audit qualified as Audit
import Fleetholm.Motion.Schedule qualified as Schedule
import Fleetholm.Motion.Pressure.Advance qualified as Pressure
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
        ["prepare",path] -> do
            input <- if path == "-" then T.getContents else T.readFile path
            prepareProgram path input
        ["compile-demo",path] -> demo False Nothing path
        ["compile-demo","--compensated",path] -> demo True Nothing path
        ["compile-demo","--config",config,path] -> demo False (Just config) path
        ["compile-demo","--compensated","--config",config,path] -> demo True (Just config) path
        ["compile-demo","--config",config,"--compensated",path] -> demo True (Just config) path
        "klipper" : rest -> do
            let keepGoing = "--keep-going" `elem` rest
                paths = filter (/= "--keep-going") rest
            case paths of
                [] -> process keepGoing "<stdin>" stdin
                ["-"] -> process keepGoing "<stdin>" stdin
                [path] -> withFile path ReadMode (process keepGoing path)
                _ -> usage >> exitFailure
        _ -> usage >> exitFailure
  where
    demo compensated config path = do
        input <- if path == "-" then T.getContents else T.readFile path
        compileDemo compensated config path input

usage :: IO ()
usage = putStrLn $ unlines
    [ "fleetholm klipper [FILE|-] [--keep-going]"
    , "fleetholm prepare FILE|-"
    , "prepare validates a complete file and lists source-located requests without executing them."
    , "fleetholm compile-demo [--compensated] [--config CONFIG] FILE|-"
    , "compile-demo emits an offline command listing for a synthetic Cartesian profile."
    , "--config reads Cartesian/CoreXY motion, extrusion and per-motor scales from CONFIG."
    , "It still assumes homed zero, permits extrusion, and uses a synthetic 1 MHz device."
    , "--compensated uses configured shaping and pressure advance, or synthetic transforms without --config."
    , "Interpret the experimental Klipper-dialect subset into shared IR (JSON lines)."
    , "Omit FILE to read stdin. Diagnostics go to stderr. No hardware is accessed."
    , "By default, stop on the first failed line; --keep-going resumes from the last accepted session."
    , "Supported: G0 G1 G4 G20(rejected) G21 G90 G91 G92 M82 M83 M220 M221 M400."
    , "Extended: SAVE_GCODE_STATE RESTORE_GCODE_STATE SET_GCODE_OFFSET."
    ]

prepareProgram :: FilePath -> Text -> IO ()
prepareProgram name input = do
    let result = Program.prepareText name input
    forM_ (reportDiagnostics result) (T.hPutStrLn stderr . renderDiagnostic)
    case result of
        Report _ (Left _) -> exitFailure
        Report _ (Right (IR.Program nodes)) -> forM_ nodes $ \(Located loc node) ->
            T.putStrLn (T.pack (sourceName (source loc)) <> ":"
                <> shown (sourceLine (source loc)) <> ":"
                <> shown (startColumn loc) <> ": " <> describe node)
  where
    describe (IR.Embedded (Program.Service request)) = shown request
    describe (IR.Embedded (Program.GCode _)) = "prepared G-code"
    describe (IR.Move motion) = "move " <> vector (IR.coordinates (IR.target motion))
    describe (IR.Dwell delay) = "dwell " <> shown (IR.seconds delay) <> " s"
    describe IR.Barrier = "barrier"

compileDemo :: Bool -> Maybe FilePath -> FilePath -> Text -> IO ()
compileDemo compensated configuration name input = do
    profile <- either die pure Sim.cartesian
    let mode = if compensated then "compensated" else "nominal"
    (planner,grid,compensation,banner) <- case configuration of
        Nothing -> pure (Sim.planner profile,const (Sim.grid profile),Sim.compensation,
            "profile synthetic-cartesian " ++ mode ++ " 1000000-Hz 80-steps-per-mm")
        Just file -> do
            document <- ConfigFile.load file >>= requireReport
            motion <- requireReport (Config.motion document)
            extruder <- requireReport (Config.extrusion motion "extruder" document)
            pressure <- requireReport (Config.pressure "extruder" document)
            kernels <- requireReport (ConfigShaper.shapers document)
            (a,b,z,e) <- (,,,)
                <$> requireReport (Config.linearPitch "stepper_x" document)
                <*> requireReport (Config.linearPitch "stepper_y" document)
                <*> requireReport (Config.linearPitch "stepper_z" document)
                <*> requireReport (Config.linearPitch "extruder" document)
            -- These are explicit offline assumptions, not facts read from config.
            let known = Machine.establish [Machine.X,Machine.Y,Machine.Z] Machine.unknown
                channelGrid channel = Steps.grid (case channel of
                    Path.MotorA -> a; Path.MotorB -> b; Path.MotorZ -> z; Path.Extruder -> e) (millimetres 0)
                transforms = Schedule.Transforms kernels
                    (Config.pressureAdvance pressure) (Config.pressureMode pressure) Pressure.Symbolic
            settings <- either (die . show) pure (Compile.settings (Compile.SettingsSpec
                (Config.maximumSpeed motion) (Config.maximumAcceleration motion)
                (Config.junctionDeviation motion) (Config.minimumCruiseRatio motion)
                extruder Extrusion.Ready (Config.machine motion) known))
            -- Extrusion-only admission limits are not transformed-law actuator
            -- limits. None are supplied by this offline configuration slice.
            pure (settings,channelGrid,Right (transforms,mempty),
                "profile configured " ++ mode ++ " 1000000-Hz synthetic-device assumed-homed extrusion-permitted")
    let Host.Report notices result = Host.gcode planner Path.EndpointKnots name input
    forM_ notices (T.hPutStrLn stderr . renderNotice)
    (plan,_) <- either (die . show) pure result
    compileChannel <- if compensated then do
        (transforms,extrusionLimits) <- either die pure compensation
        let Schedule.Report warnings scheduled = Host.schedule transforms Audit.WarnVelocityJumps mempty extrusionLimits plan
        forM_ warnings (T.hPutStrLn stderr . MotionDiagnostics.notice)
        compiled <- either (\problems -> mapM_ (T.hPutStrLn stderr . MotionDiagnostics.problem) problems >> exitFailure) pure scheduled
        pure (\channel -> Host.scheduledChannel (Sim.lowering profile) channel (grid channel) (Steps.stepIndex 0) compiled)
      else pure (\channel -> Host.channel (Sim.lowering profile) channel (grid channel) (Steps.stepIndex 0) plan)
    -- Compile all channels before writing any command output.
    outputs <- either (die . show) pure $ traverse (\(label,channel,oid) -> do
        output <- compileChannel channel
        pure (label,oid,output))
        [("A",Path.MotorA,0),("B",Path.MotorB,1),("Z",Path.MotorZ,2),("E",Path.Extruder,3)]
    putStrLn banner
    forM_ outputs $ \(label,oid,output) -> do
        forM_ (Host.instructions output) $ \instruction -> case instruction of
            Host.Device command -> putStrLn $ unwords ["command",label,show oid,
                concatMap hex (B.unpack (Command.encode Wire.NativeBits (Sim.tags profile) (Command.objectId oid) command))]
            Host.WaitUntil (Located _ time) -> putStrLn $ unwords
                ["wait",label,show (inSeconds (Clock.timeCoordinate time))]
        putStrLn $ unwords ["end",label,show (inSeconds (Clock.timeCoordinate (Steps.time (Host.finalCursor output))))]
  where
    requireReport :: Report a -> IO a
    requireReport result = do
        forM_ (reportDiagnostics result) (T.hPutStrLn stderr . renderDiagnostic)
        case result of Report _ (Right value) -> pure value; Report _ (Left _) -> exitFailure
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
