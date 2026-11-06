{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Schedule (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Data.ByteString qualified as B
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as Text
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic (Located (..))
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Audit qualified as Audit
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.InputShaper qualified as Shaper
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Pressure.Advance qualified as Pressure
import Fleetholm.Motion.Pressure.Audit qualified as PressureAudit
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Schedule qualified as Schedule
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Vector (Vector3 (..))
import Numeric (showHex)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure
check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

run :: IO ()
run = do
    profile <- right Sim.cartesian
    let config = Sim.planner profile
        model = Compile.configuredMachine config
        source = "G1 X1 E0.02 F600\nM400\nM400\nG1 X2 E0.04\n"
        Host.Report _ planned = Host.gcode config Path.EndpointKnots "schedule.gcode" source
    (plan,_) <- right planned
    kernel <- right (Shaper.kernel ((seconds 0,1) :| [(seconds (1/50),1)]))
    window <- right (Pressure.window (seconds (1/25)))
    let transforms = Schedule.Transforms (Vector3 kernel mempty mempty) (seconds (1/20))
            (Pressure.Smoothed window) Pressure.Symbolic
        admission = Schedule.Admission (Machine.transformOf model) (Audit.fromMachine model) mempty Audit.WarnVelocityJumps
        Schedule.Report _ compiled = Schedule.compile transforms admission (Host.path plan)
    schedule <- right compiled
    let batches = toList (Schedule.batches schedule)
        active = filter ((> seconds 0) . Schedule.nominalDuration) batches
    check "barrier partition retains the empty middle batch" (length batches == 3 && length active == 2)
    forM_ active $ \batch -> do
        check "pressure's larger support determines the shared lead and tail"
            (Schedule.leadTime batch == seconds (1/50) && Schedule.tailTime batch == seconds (1/50))
        check "XYZ and E share nominal zero despite different local support origins"
            (Schedule.spatialOrigin batch == add (Schedule.outputFrom batch) (seconds (1/100))
                && Schedule.pressureOrigin batch == Schedule.outputFrom batch)
        check "batch duration accounts for support exactly once"
            (difference (Schedule.outputUntil batch) (Schedule.outputFrom batch)
                == add (Schedule.nominalDuration batch) (seconds (1/25)))
    forM_ [Path.MotorA,Path.MotorB,Path.MotorZ,Path.Extruder] $ \channel -> do
        (_,cursor) <- right (Schedule.steps channel (Host.crossingPrecision (Sim.lowering profile))
            (Sim.grid profile) (Steps.stepIndex 0) (Host.printOrigin (Sim.lowering profile)) schedule)
        check "stationary padding ends every channel on the shared schedule"
            (Steps.time cursor == Clock.after (Schedule.duration schedule) (Host.printOrigin (Sim.lowering profile)))
        check "scheduled final steps retain nominal endpoint"
            (Steps.stepCount (Steps.index cursor) == case channel of Path.MotorA -> 160; Path.Extruder -> 3; _ -> 0)
        let identity = Schedule.Transforms (Vector3 mempty mempty mempty) (seconds 0) Pressure.Disabled Pressure.Symbolic
            Schedule.Report _ identityResult = Host.schedule identity Audit.WarnVelocityJumps mempty mempty plan
        identitySchedule <- right identityResult
        nominal <- right (Host.channel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) plan)
        unchanged <- right (Host.scheduledChannel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) identitySchedule)
        check "identity transforms preserve the complete nominal command stream"
            (Host.instructions nominal == Host.instructions unchanged && Host.finalCursor nominal == Host.finalCursor unchanged
                && Host.endTick nominal == Host.endTick unchanged)
    listings <- traverse (\(label,channel,oid) -> do
        output <- right (Host.scheduledChannel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) schedule)
        let runs = [r | Host.Run r <- Host.events output]
            requested = concatMap (map Pulse.atTick . NE.toList . Compression.requests) runs
            expanded = concatMap (NE.toList . (\r -> Compression.expand (Compression.anchor r) (Compression.command r))) runs
        check "compensated commands reproduce every rounded crossing" (requested == expanded)
        let lowering = Sim.lowering profile
            sharedEnd = Clock.ceilingTick (Clock.toTicks (Host.deviceClock lowering)
                (Clock.after (Schedule.duration schedule) (Host.printOrigin lowering)))
        check "the compiled end includes shared compensation support on stationary channels too"
            (Host.endTick output == sharedEnd && all (<= Host.endTick output) expanded)
        pure $ [case instruction of
                Host.Device command -> unwords ["command",label,show oid,
                    concatMap hex (B.unpack (Command.encode Wire.NativeBits (Sim.tags profile) (Command.objectId oid) command))]
                Host.WaitUntil (Located _ time) -> unwords ["wait",label,show (inSeconds (Clock.timeCoordinate time))]
            | instruction <- Host.instructions output]
            ++ [unwords ["end",label,show (inSeconds (Clock.timeCoordinate (Steps.time (Host.finalCursor output))))]])
        [("A",Path.MotorA,0),("B",Path.MotorB,1),("Z",Path.MotorZ,2),("E",Path.Extruder,3)]
    (status,stdout,stderr) <- readProcessWithExitCode "fleetholm" ["compile-demo","--compensated","-"] (Text.unpack source)
    check ("compensated CLI agrees with the scheduled library: " ++ stderr)
        (status == ExitSuccess && lines stdout == "profile synthetic-cartesian compensated 1000000-Hz 80-steps-per-mm" : concat listings)
    zeroSpatial <- right (Audit.limits [Audit.SpatialSpeedAtMost (millimetresPerSecond 0)])
    zeroExtrusion <- right (PressureAudit.limits [PressureAudit.SpeedAtMost (millimetresPerSecond 0)])
    let Schedule.Report _ rejected = Host.schedule transforms Audit.WarnVelocityJumps zeroSpatial zeroExtrusion plan
    check "independent spatial and extrusion violations accumulate across batches" $ case rejected of
        Left problems -> all (\i -> any (\p -> case p of Schedule.SpatialProblem j _ -> i == j; _ -> False) problems
            && any (\p -> case p of Schedule.ExtrusionProblem j _ -> i == j; _ -> False) problems) [0,2]
        Right _ -> False
    misplaced <- right (Audit.limits [Audit.SpeedAtMost Audit.Extrusion (millimetresPerSecond 1)])
    let Schedule.Report _ wrongBranch = Host.schedule transforms Audit.WarnVelocityJumps misplaced mempty plan
    check "extrusion constraints cannot silently audit nominal E in the spatial branch" $ case wrongBranch of
        Left problems -> any (\p -> case p of Schedule.MisplacedExtrusionConstraint _ -> True; _ -> False) problems
        Right _ -> False
    (demoStatus,demoOutput,_) <- readProcessWithExitCode "fleetholm"
        ["compile-demo","--compensated","examples/compensated.gcode"] ""
    check "the documented compensated example runs through the executable"
        (demoStatus == ExitSuccess && not (null demoOutput))
    (rejectedStatus,rejectedOutput,rejectedDiagnostics) <- readProcessWithExitCode "fleetholm"
        ["compile-demo","--compensated","examples/mixed-timeline.gcode"] ""
    check "the faster example reports its configured acceleration violation without partial output"
        (rejectedStatus /= ExitSuccess && null rejectedOutput
            && Text.isInfixOf "magnitude limit 200.0 mm/s^2" (Text.pack rejectedDiagnostics)
            && not (Text.isInfixOf "Polynomial" (Text.pack rejectedDiagnostics)))
    putStrLn "schedule: shared support, identity preservation, accumulated admission, and compensated CLI passed"
  where
    hex byte = let digits = showHex byte "" in replicate (2-length digits) '0' ++ digits
