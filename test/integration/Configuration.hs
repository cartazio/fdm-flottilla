{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Configuration (run) where

import Control.Monad (forM_, unless)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Config.Klipper qualified as Config
import Fleetholm.Diagnostic qualified as D
import Fleetholm.Host.Configuration qualified as HostConfig
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Extrusion qualified as Extrusion
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Vector (Vector3 (..))
import Firmware qualified

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
report :: D.Report a -> IO a
report (D.Report _ result) = right result

source :: T.Text
source = T.unlines
    ["[printer]", "kinematics: cartesian", "max_velocity: 300", "max_accel: 3000"
    ,"max_z_velocity: 5", "max_z_accel: 100"
    ,"[stepper_x]", "position_max: 235", "[stepper_y]", "position_max: 235"
    ,"[stepper_z]", "position_max: 250"]

run :: IO ()
run = do
    document <- report (Config.parse "machine.cfg" source)
    motion <- report (HostConfig.motion document)
    let model = HostConfig.machine motion
        known = Machine.establish [Machine.X,Machine.Y,Machine.Z] Machine.unknown
        point x y z = Machine.ToolPosition (millimetres <$> Vector3 x y z)
    check "configuration elaborates coherent motion units"
        (HostConfig.maximumSpeed motion == millimetresPerSecond 300
            && HostConfig.maximumAcceleration motion == millimetresPerSecondSquared 3000
            && Machine.verticalLimits model == Machine.Limits (millimetresPerSecond 5) (millimetresPerSecondSquared 100))
    _ <- right (Machine.admit model known (point 0 0 0) (point 235 235 250))
    check "configured workspace reaches the existing admission implementation"
        (Machine.admit model known (point 0 0 0) (point 236 0 0) == Left (Machine.OutsideBounds Machine.X NE.:| []))
    check "configuration never establishes physical reference knowledge"
        (Machine.admit model Machine.unknown (point 0 0 0) (point 1 0 0) == Left (Machine.MustReference Machine.X NE.:| []))
    extruder <- right (Extrusion.policy (Extrusion.Spec (millimetres 0.4) (squareMillimetres 2.4)
        (squareMillimetres 0.6) (millimetresPerSecond 20) (millimetresPerSecondSquared 200)
        (millimetres 50) (millimetresPerSecond 1)))
    settings <- right (Compile.settings (Compile.SettingsSpec (HostConfig.maximumSpeed motion)
        (HostConfig.maximumAcceleration motion) (millimetres 0.1) 0.5 extruder Extrusion.Cold model known))
    let Host.Report _ compiled = Host.gcode settings Path.EndpointKnots "configured.gcode" "G1 X235 F600\n"
        Host.Report _ rejected = Host.gcode settings Path.EndpointKnots "outside.gcode" "G1 X236 F600\n"
    _ <- right compiled
    check "configuration limits govern the G-code compiler"
        (case rejected of
            Left problems -> any (\case Host.PlanningProblem (D.Located _ (Compile.MachineFailure (Machine.OutsideBounds Machine.X))) -> True; _ -> False) problems
            Right _ -> False)
    scaled <- report (Config.parse "scale.cfg" (source <> "[stepper_x]\nrotation_distance: 40\nmicrosteps: 16\n"))
    pitch <- report (HostConfig.linearPitch "stepper_x" scaled)
    check "rotation distance and microsteps elaborate to a typed step pitch"
        (Steps.stepDistance pitch == millimetres (1/80))
    profile <- right Sim.cartesian
    let Host.Report _ oneMillimetre = Host.gcode settings Path.EndpointKnots "scaled.gcode" "G1 X1 F60\n"
    (one,_) <- right oneMillimetre
    output <- right (Host.channel (Sim.lowering profile) Path.MotorA
        (Steps.grid pitch (millimetres 0)) (Steps.stepIndex 0) one)
    pulses <- Firmware.pulses (Sim.tags profile) (Command.objectId 0) (Host.instructions output)
    check "configured scale governs emitted firmware pulses"
        (Steps.stepCount (Steps.index (Host.finalCursor output)) == 80 && length pulses == 80
            && all ((== Steps.Forward) . fst) pulses)
    nominal <- report (Config.parse "extruder.cfg" "[extruder]\nrotation_distance: 34.406\nmicrosteps: +1_6\n")
    nominalPitch <- report (HostConfig.linearPitch "extruder" nominal)
    check "decimal distance describes the nominal scale without a binary-float round trip"
        (Steps.stepDistance nominalPitch == millimetres (17203/1600000))
    geared <- report (Config.parse "gear.cfg"
        "[drive]\nrotation_distance: 40\nmicrosteps: 16\nfull_steps_per_rotation: 400\ngear_ratio: 50:17, 80:16\n")
    gearedPitch <- report (HostConfig.linearPitch "drive" geared)
    check "compound gears and explicit full-step count compose dimensionlessly"
        (Steps.stepDistance gearedPitch == millimetres (17/40000))
    forM_ ["0:1","1:0","-5:1","1:2:3","3:bad"] $ \ratioText -> do
        invalidGear <- report (Config.parse "gear.cfg"
            ("[drive]\nrotation_distance: 40\nmicrosteps: 16\ngear_ratio: " <> ratioText <> "\n"))
        forCode "invalid-gearing" (HostConfig.linearPitch "drive" invalidGear)
    invalidScale <- report (Config.parse "bad-scale.cfg"
        "[drive]\nrotation_distance: 0\nmicrosteps: 16.0\nfull_steps_per_rotation: 201\n")
    check "independent scale errors accumulate without fabricating a pitch"
        (case HostConfig.linearPitch "drive" invalidScale of D.Report _ (Left problems) -> length problems == 3; _ -> False)
    overridden <- report (Config.parse "overrides.cfg" (source <> "[stepper_x]\nPOSITION_MAX = 240 ; larger workspace\n"))
    changed <- report (HostConfig.motion overridden)
    _ <- right (Machine.admit (HostConfig.machine changed) known (point 0 0 0) (point 240 0 0))
    check "winning option retains its source location"
        (fmap (D.sourceLine . D.source . D.location) (Config.option "stepper_x" "position_max" overridden) == Just 14)
    raw <- report (Config.parse "macro.cfg" "[gcode_macro MOVE]\ngcode:\n  G1 X1 ; comment\n\n  G1 X2 # comment\nlabel: a;b#cut\n")
    check "raw multiline values and Klipper comment conventions survive parsing"
        (fmap D.locatedValue (Config.option "gcode_macro MOVE" "gcode" raw) == Just "\nG1 X1\n\nG1 X2"
            && fmap D.locatedValue (Config.option "gcode_macro MOVE" "label" raw) == Just "a;b")
    forCode "unsupported-include" (Config.parse "include.cfg" "[include other.cfg]\n")
    forCode "unsupported-defaults" (Config.parse "default.cfg" "[DEFAULT]\na: b\n")
    forCode "unsupported-autosave" (Config.parse "saved.cfg" "#*# [stepper_z]\n#*# position_endstop = 0.1\n")
    invalid <- report (Config.parse "invalid.cfg"
        (T.replace "max_velocity: 300" "max_velocity: nan" (T.replace "max_accel: 3000" "max_accel: -1" source)))
    check "independent numeric configuration failures accumulate"
        (case HostConfig.motion invalid of
            D.Report _ (Left problems) -> length problems == 2
            _ -> False)
    tooFast <- report (Config.parse "z.cfg" (T.replace "max_z_velocity: 5" "max_z_velocity: 301" source))
    forCode "vertical-limit" (HostConfig.motion tooFast)
    degenerate <- report (Config.parse "range.cfg" (T.replace "position_max: 235" "position_max: 0" source))
    forCode "invalid-range" (HostConfig.motion degenerate)
    forM_ ["+300.","3.e2","3_00",".3e3"] $ \number -> do
        numeric <- report (Config.parse "numeric.cfg" (T.replace "max_velocity: 300" ("max_velocity: " <> number) source))
        parsed <- report (HostConfig.motion numeric)
        check "configuration accepts decimal spelling independently of Haskell Read" (HostConfig.maximumSpeed parsed == millimetresPerSecond 300)
    forM_ ["3__00","300_","(300)","3e","3.0.0"] $ \number -> do
        numeric <- report (Config.parse "numeric.cfg" (T.replace "max_velocity: 300" ("max_velocity: " <> number) source))
        forCode "invalid-number" (HostConfig.motion numeric)
    defaults <- report (Config.parse "corexy.cfg" (T.replace "cartesian" "corexy"
        (T.unlines (filter (not . T.isPrefixOf "max_z_") (T.lines source)))))
    corexy <- report (HostConfig.motion defaults)
    check "CoreXY motion uses explicit kinematics and omitted Z limits inherit global limits"
        (Machine.transformOf (HostConfig.machine corexy) == Machine.CoreXY
            && Machine.verticalLimits (HostConfig.machine corexy)
                == Machine.Limits (millimetresPerSecond 300) (millimetresPerSecondSquared 3000))
    malformed <- pure (Config.parse "syntax.cfg" "[printer]\nbad line\nother bad line\n")
    check "independent raw configuration errors retain both source lines"
        (case malformed of D.Report _ (Left problems) -> map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList problems) == [2,3]; _ -> False)
    putStrLn "configuration: located raw options, overrides, multiline values, explicit unsupported layers, and typed machine admission passed"
  where
    forCode code (D.Report _ result) = check (T.unpack code) (case result of
        Left problems -> any ((== code) . D.diagnosticCode) problems
        Right _ -> False)
