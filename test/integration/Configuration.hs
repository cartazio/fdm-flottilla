{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Configuration (run) where

import Control.Monad (forM_, unless)
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Config.Klipper qualified as Config
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host.Configuration qualified as HostConfig
import Fleetholm.Host.Configuration.File qualified as File
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Extrusion qualified as Extrusion
import Fleetholm.Motion.Junction qualified as Junction
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Pressure.Advance qualified as Pressure
import Fleetholm.Motion.Pressure.Audit qualified as PressureAudit
import Fleetholm.Motion.Audit qualified as Audit
import Fleetholm.Motion.Schedule qualified as Schedule
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Motion.Trajectory qualified as Trajectory
import Fleetholm.Vector (Vector3 (..))
import Firmware qualified
import System.FilePath ((</>), takeFileName)
import System.Info (os)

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
    includes
    files
    autosave
    document <- File.load (fixtureRoot </> "machine.cfg") >>= report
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
    extruder <- report (HostConfig.extrusion motion "extruder" document)
    extrusion motion
    junctions extruder known
    settings <- right (Compile.settings (Compile.SettingsSpec (HostConfig.maximumSpeed motion)
        (HostConfig.maximumAcceleration motion) (HostConfig.junctionDeviation motion)
        (HostConfig.minimumCruiseRatio motion) extruder Extrusion.Cold model known))
    let Host.Report _ compiled = Host.gcode settings Path.EndpointKnots "configured.gcode" "G1 X235 F600\n"
        Host.Report _ rejected = Host.gcode settings Path.EndpointKnots "outside.gcode" "G1 X236 F600\n"
    _ <- right compiled
    check "configuration limits govern the G-code compiler"
        (case rejected of
            Left problems -> any (\case Host.PlanningProblem (D.Located _ (Compile.MachineFailure (Machine.OutsideBounds Machine.X))) -> True; _ -> False) problems
            Right _ -> False)
    pitch <- report (HostConfig.linearPitch "drive" document)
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
    hotSettings <- right (Compile.settings (Compile.SettingsSpec (HostConfig.maximumSpeed motion)
        (HostConfig.maximumAcceleration motion) (HostConfig.junctionDeviation motion)
        (HostConfig.minimumCruiseRatio motion) extruder Extrusion.Ready model known))
    pressure hotSettings profile document
    let Host.Report _ hotResult = Host.gcode hotSettings Path.EndpointKnots "extrude.gcode" "G1 E4 F6000\n"
        Host.Report _ coldResult = Host.gcode settings Path.EndpointKnots "extrude.gcode" "G1 E4 F6000\n"
    (hotPlan,_) <- right hotResult
    check "configuration does not grant thermal permission" (case coldResult of Left _ -> True; _ -> False)
    check "configured extrusion-only limits govern the compiled time law"
        (abs (fromRational (inSeconds (Path.duration (Host.path hotPlan))) - (0.3 :: Double)) < 1e-12)
    extrusionPitch <- report (HostConfig.linearPitch "extruder" document)
    extrusionOutput <- right (Host.channel (Sim.lowering profile) Path.Extruder
        (Steps.grid extrusionPitch (millimetres 0)) (Steps.stepIndex 0) hotPlan)
    extrusionPulses <- Firmware.pulses (Sim.tags profile) (Command.objectId 0) (Host.instructions extrusionOutput)
    check "configured extrusion admission, timing and drive scale reach firmware pulses"
        (length extrusionPulses == 1600 && Steps.stepCount (Steps.index (Host.finalCursor extrusionOutput)) == 1600)
    calibrated <- File.load (fixtureRoot </> "autosave.cfg") >>= report
    calibratedPitch <- report (HostConfig.linearPitch "drive" calibrated)
    calibratedOutput <- right (Host.channel (Sim.lowering profile) Path.MotorA
        (Steps.grid calibratedPitch (millimetres 0)) (Steps.stepIndex 0) one)
    calibratedPulses <- Firmware.pulses (Sim.tags profile) (Command.objectId 0) (Host.instructions calibratedOutput)
    check "saved drive scale participates in the actual command pipeline"
        (Steps.stepCount (Steps.index (Host.finalCursor calibratedOutput)) == 160 && length calibratedPulses == 160)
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
    putStrLn "configuration: located includes, overrides, cycles, chunk boundaries, typed machine admission and configured firmware pulses passed"
  where
    forCode code (D.Report _ result) = check (T.unpack code) (case result of
        Left problems -> any ((== code) . D.diagnosticCode) problems
        Right _ -> False)

includes :: IO ()
includes = do
    let resolve parent spec = pure $ fmap (map (uncurry file)) $ case (parent,D.locatedValue spec) of
            ("root.cfg","child.cfg") -> Right [("child.cfg","[drive]\na: child\nb: child\n")]
            ("root.cfg","parts/*.cfg") -> Right
                [("parts/z.cfg","[drive]\na: z\n"),("parts/a.cfg","[drive]\na: a\n")]
            ("root.cfg","parts/[az].cfg") -> Right [("parts/a.cfg","[drive]\na: bracket\n")]
            ("root.cfg","nested.cfg") -> Right [("nested.cfg","[include leaf.cfg]\n")]
            ("nested.cfg","leaf.cfg") -> Right [("leaf.cfg","[drive]\na: leaf\n")]
            ("root.cfg","cycle.cfg") -> Right [("cycle.cfg","[include root.cfg]\n")]
            ("cycle.cfg","root.cfg") -> Right [("root.cfg","[include cycle.cfg]\n")]
            (_,"broken.cfg") -> Left "cannot read broken.cfg"
            (_,"orphan.cfg") -> Right [("orphan.cfg","b: orphan\n")]
            _ -> Right []
        load = Config.parseWithIncludes resolve . file "root.cfg"
        value key = fmap D.locatedValue . Config.option "drive" key
        errors (D.Report _ result) = case result of
            Left problems -> NE.toList problems
            Right _ -> []
        codes = map D.diagnosticCode . errors
    ordered <- load "[drive]\na: parent\n[include child.cfg]\n[drive]\na: final\n" >>= report
    check "includes apply overrides in textual order" (value "a" ordered == Just "final" && value "b" ordered == Just "child")
    check "included and subsequent parent options retain original file and line"
        (fmap (D.source . D.location) (Config.option "drive" "b" ordered) == Just (D.Source "child.cfg" 3)
            && fmap (D.source . D.location) (Config.option "drive" "a" ordered) == Just (D.Source "root.cfg" 5))
    sorted <- load "[include parts/*.cfg]\n" >>= report
    check "wildcard matches are applied in filename order" (value "a" sorted == Just "z")
    repeated <- load "[include child.cfg]\n[drive]\na: between\n[include child.cfg]\n" >>= report
    check "repeated inclusion reapplies values without being a cycle" (value "a" repeated == Just "child")
    nested <- load "[include nested.cfg]\n" >>= report
    check "resolver receives the containing file for relative includes" (value "a" nested == Just "leaf")
    suffixed <- load "[include child.cfg] ignored # comment\n" >>= report
    check "include preprocessing accepts the pinned loader's trailing suffix" (value "a" suffixed == Just "child")
    bracketed <- load "[include parts/[az].cfg]\n" >>= report
    check "include header closes at the last bracket" (value "a" bracketed == Just "bracket")
    indented <- load "  [include child.cfg]\n"
    check "indented headers do not silently expand files" (codes indented == ["unsupported-include"])
    cyclic <- load "[include cycle.cfg]\n"
    check "active ancestry detects cycles at the reentering directive"
        (codes cyclic == ["recursive-include"]
            && map (D.source . D.diagnosticSpan) (errors cyclic) == [D.Source "cycle.cfg" 1])
    missing <- load "[include absent.cfg]\n[include broken.cfg]\n"
    check "missing literal and resolver errors accumulate at their directives"
        (codes missing == ["missing-include","include-resolution"]
            && map (D.sourceLine . D.source . D.diagnosticSpan) (errors missing) == [1,2])
    empty <- load "[include absent*.cfg]\n" >>= report
    plain <- report (Config.parse "root.cfg" "")
    check "unmatched wildcard is an empty expansion" (empty == plain)
    orphan <- load "[drive]\na: before\n[include orphan.cfg]\nb: after\n"
    check "neither included nor resumed chunks inherit a current section"
        (codes orphan == ["missing-section","missing-section"]
            && map (D.source . D.diagnosticSpan) (errors orphan) == [D.Source "orphan.cfg" 1,D.Source "root.cfg" 4])
    macro <- load "[drive]\na:\n  before\n[include child.cfg]\n  after\n"
    check "include boundaries terminate multiline continuation" (codes macro == ["missing-section"])
    plainLoaded <- load source >>= report
    plainParsed <- report (Config.parse "root.cfg" source)
    check "include-capable parsing preserves the single-source result" (plainLoaded == plainParsed)
    let aliases parent spec = pure $ case (parent,D.locatedValue spec) of
            ("root.cfg","aliases/*.cfg") -> Right
                [ Config.File "aliases/z.cfg" (1 :: Int) "[drive]\na: last\n"
                , Config.File "aliases/a.cfg" 2 "[include local.cfg]\n" ]
            ("aliases/a.cfg","local.cfg") -> Right [Config.File "aliases/local.cfg" 3 "[drive]\na: first\nb: nested\n"]
            ("root.cfg","self.cfg") -> Right [Config.File "another-name.cfg" 0 ""]
            _ -> Left "unexpected alias lookup context"
    aliasOrder <- Config.parseWithIncludes aliases (Config.File "root.cfg" 0 "[include aliases/*.cfg]\n") >>= report
    check "identity neither sorts overrides nor replaces the containing filename"
        (value "a" aliasOrder == Just "last" && value "b" aliasOrder == Just "nested")
    aliasCycle <- Config.parseWithIncludes aliases (Config.File "root.cfg" 0 "[include self.cfg]\n")
    check "different lookup names with equal identity form a cycle" (codes aliasCycle == ["recursive-include"])

file :: FilePath -> T.Text -> Config.File FilePath
file name = Config.File name name

fixtureRoot :: FilePath
fixtureRoot = "test" </> "fixtures" </> "configuration"

files :: IO ()
files = do
    let root = fixtureRoot
        parent = root </> "machine.cfg"
        at = D.Span (D.Source parent 1) 1 1
        matches patternText expected = do
            found <- File.resolve parent (D.Located at patternText) >>= right
            check ("filesystem pattern " ++ T.unpack patternText)
                (map (takeFileName . Config.filename) found == expected)
    document <- File.load parent >>= report
    pitch <- report (HostConfig.linearPitch "drive" document)
    check "disk includes supply the winning drive scale" (Steps.stepDistance pitch == millimetres (1/80))
    case Config.option "drive" "rotation_distance" document of
        Nothing -> fail "missing disk option"
        Just located -> do
            let origin = D.source (D.location located)
            check "disk option points to its actual winning source" (takeFileName (D.sourceName origin) == "20.cfg" && D.sourceLine origin == 2)
            matches (T.pack (D.sourceName origin)) ["20.cfg"]
    nested <- File.load (root </> "nested.cfg") >>= report
    check "relative includes use their containing directory"
        (fmap D.locatedValue (Config.option "drive" "rotation_distance" nested) == Just "40")
    matches "parts/*.cfg" ["10.cfg","20.cfg"]
    matches "parts/?0.cfg" ["10.cfg","20.cfg"]
    matches "parts/*?*?*.cfg" ["10.cfg","20.cfg"]
    matches "parts/???.cfg" []
    matches "parts/[12]0.cfg" ["10.cfg","20.cfg"]
    matches "parts/[!1]0.cfg" ["20.cfg"]
    matches "parts/[^1]0.cfg" ["10.cfg"]
    matches "parts/[]1]0.cfg" ["10.cfg"]
    matches "parts/[2-1]0.cfg" []
    matches "parts/[!2-1]0.cfg" ["10.cfg","20.cfg"]
    matches "parts/[.]hidden.cfg" []
    matches "parts/.hidden.cfg" [".hidden.cfg"]
    matches "parts/*[.]cfg" ["10.cfg","20.cfg"]
    matches "parts/*.cfg/" []
    matches "parts/*.CFG" (if os == "mingw32" then ["10.cfg","20.cfg"] else [])
    matches "parts/<10-20>.cfg" []
    matches "parts/1[[:digit:]].cfg" []
    matches "tree/**/*.cfg" ["one.cfg"]
    matches "literal[.cfg" ["literal[.cfg"]
    cycleResult <- File.load (root </> "cycle.cfg")
    check "normalized file identity catches a dot-dot cycle"
        (map D.diagnosticCode (D.reportDiagnostics cycleResult) == ["recursive-include"])
    absent <- File.load (root </> "absent.cfg")
    check "root read failure is a located diagnostic"
        (map D.diagnosticCode (D.reportDiagnostics absent) == ["configuration-read"])
    missing <- File.load (root </> "missing.cfg")
    check "missing include and directory read failures accumulate"
        (map D.diagnosticCode (D.reportDiagnostics missing) == ["missing-include","include-resolution"])
    encoding <- File.load (root </> "invalid-utf8.cfg")
    check "invalid UTF-8 is a root diagnostic rather than a decoding exception"
        (map D.diagnosticCode (D.reportDiagnostics encoding) == ["configuration-read"])
    includedEncoding <- File.load (root </> "bad-encoding.cfg")
    check "included decoding failure is attributed to its include directive"
        (map D.diagnosticCode (D.reportDiagnostics includedEncoding) == ["include-resolution"]
            && map (takeFileName . D.sourceName . D.source . D.diagnosticSpan) (D.reportDiagnostics includedEncoding) == ["bad-encoding.cfg"])

autosave :: IO ()
autosave = do
    let header = "\n#*# <---------------------- SAVE_CONFIG ---------------------->\n#*# DO NOT EDIT THIS BLOCK OR BELOW. The contents are auto-generated.\n#*#\n"
        resolver _ _ = pure (Right [file "included.cfg" "[drive]\nmicrosteps: 16\n#*# [ignored]\n#*# value: comment\n"])
        load input = Config.parseMain resolver (file "saved.cfg" input)
        value key = fmap D.locatedValue . Config.option "drive" key
        base = "[include included.cfg]\n[drive]\nrotation_distance: 40\n"
        body = "#*# [drive]\n#*# rotation_distance: invalid but shadowed\n#*# microsteps: 32\n#*# full_steps_per_rotation: 400\n"
    loaded <- load (base <> header <> body) >>= report
    check "regular and included values take precedence over saved fields"
        (value "rotation_distance" (Config.effective loaded) == Just "40"
            && value "microsteps" (Config.effective loaded) == Just "16"
            && value "full_steps_per_rotation" (Config.effective loaded) == Just "400")
    check "saved layer retains only surviving saved fields"
        (value "rotation_distance" (Config.saved loaded) == Nothing
            && value "microsteps" (Config.saved loaded) == Nothing
            && value "full_steps_per_rotation" (Config.saved loaded) == Just "400")
    check "saved option points to the physical line and column after its prefix"
        (fmap D.location (Config.option "drive" "full_steps_per_rotation" (Config.saved loaded))
            == Just (D.Span (D.Source "saved.cfg" 11) 5 33))
    check "autosave-looking comments in included files are not another overlay"
        (Config.section "ignored" (Config.effective loaded) == Nothing)
    shadowed <- load (base <> header <> "#*# [drive]\n#*# microsteps malformed duplicate\n#*#   ignored continuation\n#*# full_steps_per_rotation: 200\n") >>= report
    check "shadowed fields and their continuations are suppressed before syntax parsing"
        (value "microsteps" (Config.effective shadowed) == Just "16")
    multiline <- load (base <> header <> "#*# [mesh]\n#*# points =\n#*#   1, 2\n#*#   3, 4\n") >>= report
    check "saved multiline values preserve continuation semantics"
        (fmap D.locatedValue (Config.option "mesh" "points" (Config.saved multiline)) == Just "\n1, 2\n3, 4")
    corrupted@(D.Report warnings _) <- load (base <> header <> body <> "[drive]\nrotation_distance: 50\n")
    fallback <- report corrupted
    check "malformed envelope warns and falls back to regular configuration"
        (map D.diagnosticCode warnings == ["autosave-corrupt"]
            && value "rotation_distance" (Config.effective fallback) == Just "50"
            && value "full_steps_per_rotation" (Config.saved fallback) == Nothing)
    orphaned@(D.Report orphanWarnings _) <- load (base <> "#*# [drive]\n#*# microsteps: 32\n")
    orphan <- report orphaned
    check "orphaned autosave markers warn without changing regular values"
        (map D.diagnosticCode orphanWarnings == ["autosave-corrupt"] && value "microsteps" (Config.effective orphan) == Just "16")
    duplicate@(D.Report duplicateWarnings _) <- load (base <> header <> body <> header <> body)
    _ <- report duplicate
    check "multiple autosave headers are corruption" (map D.diagnosticCode duplicateWarnings == ["autosave-corrupt"])
    malformed <- load (base <> header <> "#*# [drive]\n#*# not an option\n")
    check "valid envelope with invalid saved syntax fails at the original source"
        (case malformed of D.Report _ (Left problems) -> map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList problems) == [9]; _ -> False)
    failedFallback <- load ("[drive]\nbad option\n" <> header <> "unprefixed text\n")
    check "autosave warning survives failure while parsing the fallback"
        (case failedFallback of
            D.Report notices (Left problems) -> map D.diagnosticCode notices == ["autosave-corrupt"]
                && any ((== "invalid-option") . D.diagnosticCode) problems
            _ -> False)
    badScale <- load (base <> header <> "#*# [drive]\n#*# full_steps_per_rotation: nope\n") >>= report
    check "saved semantic errors retain their physical source location"
        (case HostConfig.linearPitch "drive" (Config.effective badScale) of
            D.Report _ (Left problems) -> map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList problems) == [9]
            _ -> False)
    regular <- load base >>= report
    plain <- Config.parseWithIncludes resolver (file "saved.cfg" "[drive]\nrotation_distance: 40\n") >>= report
    check "an absent autosave layer contains no saved values" (Config.section "drive" (Config.saved regular) == Nothing
        && value "rotation_distance" (Config.effective regular) == value "rotation_distance" plain)

extrusion :: HostConfig.Motion -> IO ()
extrusion motion = do
    let base = "[extruder]\nnozzle_diameter: 0.4\nfilament_diameter: 1.75\n"
        policy input = report (Config.parse "extrusion.cfg" input) >>= report . HostConfig.extrusion motion "extruder"
        limits p = case Extrusion.admit p Extrusion.Ready Extrusion.FilamentOnly (Extrusion.FilamentTravel (millimetres 1)) of
            Extrusion.Assessment _ (Right admitted) -> Extrusion.pathLimits admitted
            _ -> Nothing
        close x y = abs (x-y) <= 1e-11 * max 1 (max (abs x) (abs y))
        has problem (Extrusion.Assessment _ result) = case result of Left problems -> problem `elem` problems; Right _ -> False
    defaults <- policy base
    enlarged <- policy (base <> "max_extrude_cross_section: 2.4\n")
    let expectedRatio = 0.64 / (pi * 0.875 * 0.875)
    check "default extrusion-only limits use nozzle area and global motion limits"
        (case limits defaults of
            Just (Extrusion.Limits v a) -> close (inMillimetresPerSecond v) (300 * expectedRatio)
                && close (inMillimetresPerSecondSquared a) (3000 * expectedRatio)
            _ -> False)
    check "cross-section override does not rescale extrusion-only defaults" (limits enlarged == limits defaults)
    segment <- right (Junction.segment (Junction.Spec (millimetres <$> Vector3 10 0 0)
        (millimetresPerSecond 100) (millimetresPerSecondSquared 1000) (millimetres 0.1) 0.5))
    let deposit p = Extrusion.admit p Extrusion.Ready (Extrusion.Spatial segment) (Extrusion.FilamentTravel (millimetres 4))
    check "cross-section override independently changes deposition admission"
        (has Extrusion.ExcessiveCrossSection (deposit defaults)
            && case deposit enlarged of Extrusion.Assessment _ (Right _) -> True; _ -> False)
    explicit <- policy (base <> "max_extrude_only_velocity: 12\nmax_extrude_only_accel: 80\n")
    check "explicit filament limits retain their units"
        (limits explicit == Just (Extrusion.Limits (millimetresPerSecond 12) (millimetresPerSecondSquared 80)))
    check "default distance remains 50 mm"
        (has Extrusion.ExcessiveFilamentTravel (Extrusion.admit defaults Extrusion.Ready Extrusion.FilamentOnly (Extrusion.FilamentTravel (millimetres 51))))
    zero <- policy (base <> "max_extrude_only_distance: 0\ninstantaneous_corner_velocity: 0\n")
    check "zero distance limit is valid configuration and rejects nonzero filament-only travel"
        (has Extrusion.ExcessiveFilamentTravel (Extrusion.admit zero Extrusion.Ready Extrusion.FilamentOnly (Extrusion.FilamentTravel (millimetres 1))))
    invalid <- report (Config.parse "invalid-extrusion.cfg"
        "[extruder]\nnozzle_diameter: 0\nfilament_diameter: nan\nmax_extrude_cross_section: -1\nmax_extrude_only_velocity: 0\nmax_extrude_only_accel: -1\nmax_extrude_only_distance: -1\ninstantaneous_corner_velocity: -1\n")
    check "independent invalid extrusion options accumulate"
        (case HostConfig.extrusion motion "extruder" invalid of D.Report _ (Left problems) -> length problems == 7; _ -> False)
    narrow <- report (Config.parse "diameter.cfg" "[extruder]\nnozzle_diameter: 0.8\nfilament_diameter: 0.4\n")
    check "filament diameter must be at least the nozzle diameter with precise attribution"
        (case HostConfig.extrusion motion "extruder" narrow of
            D.Report _ (Left problems) -> map D.diagnosticCode (NE.toList problems) == ["filament-diameter"]
                && map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList problems) == [3]
            _ -> False)

junctions :: Extrusion.Policy -> Machine.Knowledge -> IO ()
junctions extruder known = do
    let readMotion fields = report (Config.parse "junction.cfg" (source <> "\n[printer]\n" <> fields)) >>= report . HostConfig.motion
        compile config text = do
            settings <- right (Compile.settings (Compile.SettingsSpec (HostConfig.maximumSpeed config)
                (HostConfig.maximumAcceleration config) (HostConfig.junctionDeviation config)
                (HostConfig.minimumCruiseRatio config) extruder Extrusion.Cold (HostConfig.machine config) known))
            (program,_) <- report (G.run G.initial (G.interpretText "junction.gcode" text))
            let Compile.Compilation _ result = Compile.run settings IR.origin (Compile.emitProgram program)
            snd <$> right result
        near expected actual = abs (actual - expected) < 1e-10
        cornerProgram = "G1 X100 F6000\nG1 Y100\n"
        cornerSpeed trace = case [move | D.Located _ (Compile.Motion move) <- Compile.events trace] of
            [_,second] -> case Trajectory.phases (Compile.profile second) of
                phase:_ -> pure (inMillimetresPerSecond (Trajectory.phaseStartSpeed phase))
                [] -> fail "second corner move has no phases"
            _ -> fail "corner fixture must compile to two moves"
    defaults <- readMotion ""
    check "configured default junction deviation has length units"
        (near (25 * (sqrt 2 - 1) / 3000) (inMillimetres (HostConfig.junctionDeviation defaults))
            && HostConfig.minimumCruiseRatio defaults == 0.5)
    defaultCorner <- compile defaults cornerProgram >>= cornerSpeed
    check "default square corner velocity reaches the planned junction" (near 5 defaultCorner)
    faster <- readMotion "square_corner_velocity: 12\nminimum_cruise_ratio: 0\n"
    fastCorner <- compile faster cornerProgram >>= cornerSpeed
    check "explicit square corner velocity changes the planned junction" (near 12 fastCorner)
    stopped <- readMotion "square_corner_velocity: 0\n"
    stoppedCorner <- compile stopped cornerProgram >>= cornerSpeed
    check "zero square corner velocity brings a right-angle junction to rest" (stoppedCorner == 0)
    cruise <- readMotion "minimum_cruise_ratio: 0.75\n"
    cruiseTrace <- compile cruise "G1 X1 F18000\n"
    -- The ramps occupy 0.25 mm, so v_peak^2 = 3000 * 0.25.
    -- Their combined time is 0.5/v_peak; cruising adds 0.75/v_peak.
    check "configured cruise ratio changes the short-move time law"
        (near (1.25 / sqrt 750) (inSeconds (Compile.duration cruiseTrace)))
    forM_ ["-0.1","1","nan"] $ \value -> do
        invalid <- report (Config.parse "junction.cfg" (source <> "\n[printer]\nminimum_cruise_ratio: " <> value <> "\n"))
        check "invalid cruise ratios fail at configuration elaboration"
            (case HostConfig.motion invalid of D.Report _ (Left _) -> True; _ -> False)
    invalid <- report (Config.parse "junction.cfg" (source <> "\n[printer]\nsquare_corner_velocity: -1\nminimum_cruise_ratio: 1\n"))
    check "independent corner and cruise errors accumulate at their option lines"
        (case HostConfig.motion invalid of
            D.Report _ (Left problems) -> map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList problems)
                == [length (T.lines source) + 3, length (T.lines source) + 4]
            _ -> False)

pressure :: Compile.Settings -> Sim.Profile -> Config.Document -> IO ()
pressure settings profile document = do
    let readSettings text = report (Config.parse "pressure.cfg" ("[extruder]\n" <> text)) >>= report . HostConfig.pressure "extruder"
        transforms configured = Schedule.Transforms (Vector3 mempty mempty mempty)
            (HostConfig.pressureAdvance configured) (HostConfig.pressureMode configured) Pressure.Symbolic
    disabled <- readSettings ""
    check "startup pressure defaults retain width but disable compensation"
        (HostConfig.pressureAdvance disabled == seconds 0
            && Pressure.halfWidth (HostConfig.pressureWindow disabled) == seconds (1/50)
            && HostConfig.pressureMode disabled == Pressure.Disabled)
    configured <- report (HostConfig.pressure "extruder" document)
    check "configured pressure coefficient and smoothing width have time units"
        (HostConfig.pressureAdvance configured == seconds (1/20)
            && Pressure.halfWidth (HostConfig.pressureWindow configured) == seconds (1/50)
            && HostConfig.pressureMode configured == Pressure.Smoothed (HostConfig.pressureWindow configured))
    widest <- readSettings "pressure_advance: 0.1\npressure_advance_smooth_time: 0.200\n"
    check "startup smoothing upper boundary is inclusive" (Pressure.halfWidth (HostConfig.pressureWindow widest) == seconds (1/10))
    forM_ ["0","-0.01","0.201","nan"] $ \width -> do
        invalid <- report (Config.parse "pressure.cfg" ("[extruder]\npressure_advance: 0\npressure_advance_smooth_time: " <> width <> "\n"))
        check "startup width remains validated when advance is disabled"
            (case HostConfig.pressure "extruder" invalid of D.Report _ (Left _) -> True; _ -> False)
    invalid <- report (Config.parse "pressure.cfg" "[extruder]\npressure_advance: -1\npressure_advance_smooth_time: 0.21\n")
    check "independent pressure configuration errors accumulate at their sources"
        (case HostConfig.pressure "extruder" invalid of
            D.Report _ (Left problems) -> map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList problems) == [2,3]
            _ -> False)
    let Host.Report _ planned = Host.gcode settings Path.EndpointKnots "pressure.gcode" "G1 X1 E0.02 F600\n"
    (plan,_) <- right planned
    -- Additional limits on the transformed law; extrusion-only defaults do not
    -- silently become bounds on every compensated deposition.
    bounds <- right (PressureAudit.limits [PressureAudit.SpeedAtMost (millimetresPerSecond 20),
        PressureAudit.AccelerationAtMost (millimetresPerSecondSquared 200)])
    let Schedule.Report _ enabledResult = Host.schedule (transforms configured) Audit.WarnVelocityJumps mempty bounds plan
        Schedule.Report _ disabledResult = Host.schedule (transforms disabled) Audit.WarnVelocityJumps mempty bounds plan
    enabled <- right enabledResult
    inactive <- right disabledResult
    check "configured smoothing contributes its full support to the shared schedule"
        (Schedule.duration enabled == add (Path.duration (Host.path plan)) (seconds (1/25))
            && Schedule.duration inactive == Path.duration (Host.path plan))
    pitch <- report (HostConfig.linearPitch "extruder" document)
    let grid = Steps.grid pitch (millimetres 0)
        lower = Host.scheduledChannel (Sim.lowering profile) Path.Extruder grid (Steps.stepIndex 0)
    output <- right (lower enabled)
    identity <- right (lower inactive)
    nominal <- right (Host.channel (Sim.lowering profile) Path.Extruder grid (Steps.stepIndex 0) plan)
    check "disabled configured compensation preserves nominal firmware commands"
        (Host.instructions identity == Host.instructions nominal)
    pulses <- Firmware.pulses (Sim.tags profile) (Command.objectId 0) (Host.instructions output)
    check "configured pressure advance changes pulses while preserving final commanded extrusion"
        (Host.instructions output /= Host.instructions nominal
            && any ((== Steps.Backward) . fst) pulses
            && sum [if direction == Steps.Forward then 1 else -1 :: Int | (direction,_) <- pulses] == 8
            && Steps.stepCount (Steps.index (Host.finalCursor output)) == 8)
