-- Explicit synthetic machine profile for offline integration.
-- Author: Carter Schonwald
module Fleetholm.Host.Simulation (Device, Profile, cartesian, coreXY, planner, lowering, grid, tags, compensation) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as Clock
import Fleetholm.Host qualified as Host
import Fleetholm.Mechanics
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Extrusion qualified as Extrusion
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.InputShaper qualified as Shaper
import Fleetholm.Motion.Pressure.Advance qualified as Pressure
import Fleetholm.Motion.Pressure.Audit qualified as PressureAudit
import Fleetholm.Motion.Schedule qualified as Schedule
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Vector (Vector3 (..))

data Device
data Profile = Profile !Compile.Settings !(Host.Lowering Device) !(Steps.Pitch Length) !(Command.Tags Device)

planner :: Profile -> Compile.Settings
planner (Profile config _ _ _) = config
lowering :: Profile -> Host.Lowering Device
lowering (Profile _ config _ _) = config
grid :: Profile -> Steps.Grid Length actuator
grid (Profile _ _ pitch _) = Steps.grid pitch (millimetres 0)
tags :: Profile -> Command.Tags Device
tags (Profile _ _ _ commands) = commands

-- Synthetic unequal supports exercise alignment: X has a 10 ms lead/tail,
-- pressure smoothing 20 ms. Filament limits are declared simulation bounds;
-- they are not inferred from the final E coordinate or measured on hardware.
compensation :: Either String (Schedule.Transforms,PressureAudit.Limits)
compensation = do
    kernel <- first show (Shaper.kernel ((seconds 0,1) :| [(seconds (1/50),1)]))
    window <- first show (Pressure.window (seconds (1/25)))
    limits <- first show (PressureAudit.limits [PressureAudit.SpeedAtMost (millimetresPerSecond 20),
        PressureAudit.AccelerationAtMost (millimetresPerSecondSquared 200)])
    pure (Schedule.Transforms (Vector3 kernel mempty mempty) (seconds (1/20))
        (Pressure.Smoothed window) Pressure.Symbolic,limits)

-- No measured-printer claims: all axes start at zero and are assumed homed,
-- extrusion is permitted, each motor uses 80 steps/mm, the clock is 1 MHz,
-- and the dictionary's command IDs are fabricated. The 1 ps root enclosure
-- is an arithmetic setting, not a physical clock-accuracy claim.
cartesian, coreXY :: Either String Profile
cartesian = profile Machine.Cartesian
coreXY = profile Machine.CoreXY

profile :: Machine.Transform -> Either String Profile
profile transform = do
    xy <- checked (Machine.interval (millimetres 0) (millimetres 235))
    z <- checked (Machine.interval (millimetres 0) (millimetres 250))
    machine <- checked (Machine.machine transform (Vector3 xy xy z)
        (millimetresPerSecond 5) (millimetresPerSecondSquared 100))
    extruder <- checked (Extrusion.policy (Extrusion.Spec (millimetres 0.4) (squareMillimetres 2.4)
        (squareMillimetres 0.6) (millimetresPerSecond 20) (millimetresPerSecondSquared 200)
        (millimetres 50) (millimetresPerSecond 1)))
    config <- checked (Compile.settings (Compile.SettingsSpec (millimetresPerSecond 300)
        (millimetresPerSecondSquared 1000) (millimetres 0.1) 0.5 extruder Extrusion.Ready
        machine (Machine.establish [Machine.X,Machine.Y,Machine.Z] Machine.unknown)))
    rate <- checked (Clock.rate 1000000)
    precision <- checked (Steps.precision (seconds (1/1000000000000)))
    tolerance <- checked (Compression.maxEarlyTicks 0)
    pitch <- checked (Steps.pitch (millimetres (1/80)))
    commands <- checked (Command.tags (Command.tag 1) (Command.tag 2) (Command.tag 3))
    let origin = Clock.printTime (seconds 1)
        clock = Clock.clock (Clock.printTime (seconds 0)) (Clock.tickPosition 0) rate
        lower = Host.Lowering origin clock (Clock.tick 0) precision Pulse.NearestTiesUp Compression.LatestEnd tolerance
    pure (Profile config lower pitch commands)
  where
    checked :: Show e => Either e a -> Either String a
    checked = first show
