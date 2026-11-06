{-# LANGUAGE OverloadedStrings #-}
-- Selected Klipper status vocabulary, projected from a nominal controller.
-- Author: Carter Schonwald
module Fleetholm.Chrome.Moonraker.Objects (status, stateName, message, help, developmentName) where

import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Foldable (toList)
import Data.Text (Text)
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host.Simulation.Controller qualified as C
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Machine qualified as Machine

developmentName :: Text
developmentName = "Fleetholm — NOMINAL SIMULATION"
stateName :: C.Controller -> Text
stateName controller = if C.halted controller then "shutdown" else "ready"
message :: C.Controller -> Text
message controller = if C.halted controller
    then "Nominal simulation stopped. Restart resets the development machine."
    else "Development simulation: compiled trajectories only; no MCU, heaters, or physical printer connected."

help :: Value
help = object [Key.fromText name .= description | (name,description) <- commands]
  where
    commands :: [(Text,Text)]
    commands = [("G0","Linear move"),("G1","Linear move"),("G4","Dwell")
        ,("G21","Millimetres"),("G90","Absolute coordinates"),("G91","Relative coordinates")
        ,("G92","Set logical position"),("M82","Absolute extrusion"),("M83","Relative extrusion")
        ,("M220","Feed override"),("M221","Extrusion override")
        ,("M400","Wait for nominal motion"),("M114","Report admitted G-code position")
        ,("M112","Stop nominal simulation"),("RESTART","Reset nominal simulation")
        ,("SAVE_GCODE_STATE","Save modal state"),("RESTORE_GCODE_STATE","Restore modal state")
        ,("SET_GCODE_OFFSET","Set coordinate offset")]

status :: Compile.Settings -> C.Controller -> Object
status settings controller = KM.fromList
    [ ("webhooks",object ["state" .= stateName controller,"state_message" .= message controller])
    , ("gcode",object ["commands" .= help])
    , ("gcode_move",object
        ["position" .= coords (G.machinePosition view), "gcode_position" .= coords (G.logicalPosition view)
        ,"homing_origin" .= coords (G.homingPosition view),"absolute_coordinates" .= (G.coordinateMode view == G.Absolute)
        ,"absolute_extrude" .= G.absoluteExtrusion view,"speed" .= G.feedMillimetersPerSecond view
        ,"speed_factor" .= G.feedOverride view,"extrude_factor" .= G.extrusionOverride view])
    , ("toolhead",object (["position" .= coords (G.machinePosition view),"homed_axes" .= String "xyz"
        ,"axis_minimum" .= (map (inMillimetres . fst) bounds ++ [0])
        ,"axis_maximum" .= (map (inMillimetres . snd) bounds ++ [0]),"extruder" .= String ""] ++ limits))
    , ("motion_report",object ["live_position" .= coords (IR.coordinates (C.position controller))])
    , ("display_status",object ["message" .= developmentName])
    , ("configfile",object ["config" .= configuration,"settings" .= configuration
        ,"save_config_pending" .= False,"warnings" .= ([] :: [Value])])
    ]
  where
    view = C.admitted controller
    machine = Compile.configuredMachine settings
    spec = Compile.specification settings
    acceleration = inMillimetresPerSecondSquared (Compile.spatialAcceleration spec)
    -- Inverse of the pinned Klipper toolhead._calc_junction_deviation relation.
    squareCornerVelocity = sqrt (inMillimetres (Compile.junctionDeviation spec) * acceleration / (sqrt 2 - 1))
    limits = ["max_velocity" .= inMillimetresPerSecond (Compile.maximumSpatialSpeed spec)
        ,"max_accel" .= acceleration,"minimum_cruise_ratio" .= Compile.minimumCruiseRatio spec
        ,"square_corner_velocity" .= squareCornerVelocity]
    bounds = map Machine.intervalBounds (toList (Machine.workspace machine))
    coords = toList
    kinematics = case Machine.transformOf machine of Machine.CoreXY -> "corexy"; Machine.Cartesian -> "cartesian"
    configuration = object $ ("display_status" .= object []) :
        ("printer" .= object (("kinematics" .= (kinematics :: Text)):limits)) :
        [Key.fromText name .= object ["position_min" .= inMillimetres low,"position_max" .= inMillimetres high]
        | (name,(low,high)) <- zip ["stepper_x","stepper_y","stepper_z"] bounds]
