{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Main (main) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as Text
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic (Located (..), diagnosticCode)
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Analysis qualified as Analysis
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics (inSeconds)
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Steps qualified as Steps
import Numeric (showHex)
import System.Exit (ExitCode (..))
import System.Environment (getArgs)
import System.IO qualified as IO
import System.Process (readProcessWithExitCode)
import Schedule qualified
import Rotary qualified
import Head qualified
import Publication qualified
import Configuration qualified
import ConfigurationCLI qualified
import ShaperConfiguration qualified
import Dictionary qualified
import Identify qualified
import Connection qualified
import FirmwareConfiguration qualified
import StepperConfiguration qualified
import StepperSignal qualified
import TMC2209 qualified
import ConfigurationImage qualified
import HandleTransport qualified
import ReservationReceipt qualified
import Preload qualified
import Trigger qualified
import TriggerAdmission qualified
import Contact qualified
import Admission qualified
import Program qualified
import Heating qualified
import PWM qualified
import PWMAdmission qualified
import ADC qualified

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["--transport-peer",mode] -> HandleTransport.peerMain mode
        ["--transport-check"] -> HandleTransport.run
        _ -> integration

integration :: IO ()
integration = do
    IO.hSetBuffering IO.stdout IO.LineBuffering
    Admission.run
    Program.run
    Heating.run
    PWM.run
    PWMAdmission.run
    ADC.run
    Configuration.run
    ConfigurationCLI.run
    ShaperConfiguration.run
    Dictionary.run
    FirmwareConfiguration.run
    StepperConfiguration.run
    StepperSignal.run
    TMC2209.run
    ConfigurationImage.run
    Preload.run
    Trigger.run
    TriggerAdmission.run
    Contact.run
    Identify.run
    Connection.run
    HandleTransport.run
    ReservationReceipt.run
    Publication.run
    Head.run
    Rotary.run
    Schedule.run
    profile <- right Sim.cartesian
    let source = "G1 X1 E0.02 F600\nM400\nG4 P20\nG1 X0 E0\nM400\nM400\nG4 P50\n"
    block <- case G.parseBlock "roundtrip.gcode" source of D.Report _ result -> right result
    analyzed <- case Analysis.analyze G.initial block of D.Report _ result -> right result
    let Host.Report _ result = Host.fromIR (Sim.planner profile) Path.EndpointKnots IR.origin (Analysis.program analyzed)
    plan <- right result
    listings <- traverse (\(label,channel,oid) -> do
        output <- right (Host.channel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) plan)
        let runs = [r | Host.Run r <- Host.events output]
            waits = [t | Host.Await (Located _ t) <- Host.events output]
            requested = concatMap (map Pulse.atTick . NE.toList . Compression.requests) runs
            expanded = concatMap (NE.toList . (\r -> Compression.expand (Compression.anchor r) (Compression.command r))) runs
        check "zero-tolerance commands reproduce every requested tick" (expanded == requested)
        check "barriers survive, including repeated and stationary barriers" (length waits == 3 && waits !! 1 == waits !! 2)
        check "forward/backward motion returns each motor to its original cell" (Steps.stepCount (Steps.index (Host.finalCursor output)) == 0)
        check "all channels finish on the same print timeline"
            (Steps.time (Host.finalCursor output) == Clock.after (Path.duration (Host.path plan)) (Host.printOrigin (Sim.lowering profile)))
        check "the retained end bound covers every encoded firmware pulse"
            (all (<= Host.endTick output) expanded)
        check "stationary axes emit no pulse commands" (channel `notElem` [Path.MotorB,Path.MotorZ] || null runs)
        check "moving axes really generated steps" (channel `elem` [Path.MotorB,Path.MotorZ] || not (null runs))
        check "round trip has the expected pulse count, not merely cancelling counts"
            (length requested == case channel of Path.MotorA -> 160; Path.Extruder -> 4; _ -> 0)
        check "barriers do not reset a stepper's clock"
            (length [() | Host.Device (Command.ResetClock _) <- Host.instructions output] == 1)
        check "trailing dwell remains part of the output timeline"
            (all (< Steps.time (Host.finalCursor output)) waits)
        forM_ (Host.instructions output) $ \instruction -> case instruction of
            Host.Device command -> do
                let bytes = Command.encode Wire.NativeBits (Sim.tags profile) (Command.objectId 0) command
                (decoded,rest) <- right (Command.decode (Sim.tags profile) (Command.objectId 0) bytes)
                check "actual firmware bytes decode to the generated command" (decoded == command && B.null rest)
            Host.WaitUntil _ -> pure ()
        pure $ [case instruction of
                Host.Device command -> unwords ["command",label,show oid,
                    concatMap hex (B.unpack (Command.encode Wire.NativeBits (Sim.tags profile) (Command.objectId oid) command))]
                Host.WaitUntil (Located _ time) -> unwords ["wait",label,show (inSeconds (Clock.timeCoordinate time))]
             | instruction <- Host.instructions output]
             ++ [unwords ["end",label,show (inSeconds (Clock.timeCoordinate (Steps.time (Host.finalCursor output))))]])
        [("A",Path.MotorA,0),("B",Path.MotorB,1),("Z",Path.MotorZ,2),("E",Path.Extruder,3)]
    (status,stdout,_) <- readProcessWithExitCode "fleetholm" ["compile-demo","-"] (Text.unpack source)
    check "CLI executes the same library compilation for all four channels"
        (status == ExitSuccess && lines stdout == "profile synthetic-cartesian nominal 1000000-Hz 80-steps-per-mm" : concat listings)
    let Host.Report warnings rejected = Host.gcode (Sim.planner profile) Path.EndpointKnots "bad.gcode" "G1 X236 F600 Q1"
    check "machine rejection yields no output plan" (either (const True) (const False) rejected)
    check "frontend warnings survive dependent planning failure"
        (any (\notice -> case notice of Host.FrontendNotice d -> diagnosticCode d == "unused-word"; _ -> False) warnings)
    forM_ ["G1 X236 F600","G1 X1 F600\nG1 X1.2.3"] $ \bad -> do
        (failed,output,diagnostics) <- readProcessWithExitCode "fleetholm" ["compile-demo","-"] bad
        check "CLI failures produce diagnostics and no partial command listing"
            (failed /= ExitSuccess && null output && not (null diagnostics))
    putStrLn "integration: library and CLI agree through firmware bytes; reversal, dwell, barriers, stationary axes, and rejection passed"
  where
    hex byte = let digits = showHex byte "" in replicate (2-length digits) '0' ++ digits
