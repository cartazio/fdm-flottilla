{-# LANGUAGE OverloadedStrings #-}
-- Whole-file preparation keeps runtime requests explicit and ordered.
-- Author: Carter Schonwald
module Program (run) where

import Control.Monad (unless)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.List (isInfixOf)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host.Klipper.Program qualified as P
import Fleetholm.IR qualified as IR
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Runtime.Thermal.Types qualified as T

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
success :: Report a -> IO a
success (Report _ result) = either (fail . show) pure result
prepare :: Text -> IO (Report (IR.Program P.Operation))
prepare = pure . P.prepareText "host-program.gcode"
requests :: IR.Program P.Operation -> [(Int,P.Request)]
requests (IR.Program nodes) = [(sourceLine (source loc),request)
    | Located loc (IR.Embedded (P.Service request)) <- nodes]
target :: Double -> IO P.Target
target value = maybe (fail "fixture temperature") (pure . P.Temperature) (T.temperature value)

run :: IO ()
run = do
    bed <- target 60
    hotend <- target 200
    bedDegrees <- maybe (fail "bed fixture") pure (T.temperature 60)
    hotendDegrees <- maybe (fail "hotend fixture") pure (T.temperature 200)
    full <- prepare "M140 S60\nG90\nG28\nG1 Z5 F3000\nM190 S60\nM109 S200\nG1 X10 E1\nM104 S0\nM107\nM84" >>= success
    zeroFan <- maybe (fail "fixture fan") pure (P.fanDemand 0)
    check "whole-file preparation preserves typed requests and their source lines"
        (requests full == [(1,P.SetTarget P.Bed bed),(3,P.Home (M.X :| [M.Y,M.Z]))
                         ,(5,P.SetAndWait P.Bed bedDegrees)
                         ,(6,P.SetAndWait P.ActiveExtruder hotendDegrees)
                         ,(8,P.SetTarget P.ActiveExtruder P.Off),(9,P.SetFan zeroFan),(10,P.DisableMotors)])
    let IR.Program nodes = full
        blocks = [block | Located _ (IR.Embedded (P.GCode block)) <- nodes]
    check "source motion remains prepared language rather than disappearing" (length blocks == 3)
    (_,state) <- success (G.run G.initial (mconcat <$> traverse G.interpretPrepared blocks))
    check "prepared modal/motion blocks retain their existing frontend meaning"
        (G.machinePosition (G.snapshot state) == IR.XYZE 10 0 5 1)
    off <- prepare "M109 S0\nM190\nM104 T2" >>= success
    check "off requests never acquire a temperature wait"
        (map snd (requests off) == [P.SetTarget P.ActiveExtruder P.Off,P.SetTarget P.Bed P.Off
                                  ,P.SetTarget (P.Extruder 2) P.Off])
    selected <- prepare "M109 T+2 S200\nG28 Y X0\nSET_HEATER_TEMPERATURE HEATER=chamber TARGET=60." >>= success
    check "heater selectors and homing axis presence have explicit meanings"
        (map snd (requests selected) == [P.SetAndWait (P.Extruder 2) hotendDegrees
                                      ,P.Home (M.X :| [M.Y]),P.SetTarget (P.Named "chamber") bed])
    fans <- prepare "M106\nM106 S127.5\nM106 S300\nM107" >>= success
    check "fan requests retain normalized demand before configured output limiting"
        ([P.fanFraction demand | (_,P.SetFan demand) <- requests fans] == [1,0.5,300/255,0])
    duplicateReport <- prepare "M104 S180 S200"
    duplicate <- success duplicateReport
    check "the last repeated parameter determines the requested target"
        (map snd (requests duplicate) == [P.SetTarget P.ActiveExtruder hotend])
    check "syntax warnings survive the preparation boundary"
        (map diagnosticCode (reportWarnings duplicateReport) == ["duplicate-word"])
    rejected <- prepare "M104 S--1 T-1 Q7\nM106 S-1\nSET_HEATER_TEMPERATURE TARGET=60\nG1 F0"
    check "independent errors across host and modal commands accumulate"
        (length [() | diagnostic <- reportDiagnostics rejected,severity diagnostic == Error] == 5)
    check "warnings survive failed whole-program preparation"
        (map diagnosticCode (reportWarnings rejected) == ["unused-word"])
    unknown <- prepare "SOME_MACRO"
    check "unresolved commands are not silently accepted as runtime effects"
        (map diagnosticCode (reportDiagnostics unknown) == ["unsupported-command"])
    (status,output,_) <- readProcessWithExitCode "fleetholm" ["prepare","-"] "M140 S60\nG28\nG1 X10\nM109 S200\n"
    check "the CLI exposes whole-program preparation without executing requests"
        (status == ExitSuccess && all (`isInfixOf` output) ["SetTarget","Home","prepared G-code","SetAndWait"])
    (failed,partial,errors) <- readProcessWithExitCode "fleetholm" ["prepare","-"] "M104 S--1\nM106 S-1"
    check "whole-file preparation errors produce no partial listing"
        (failed /= ExitSuccess && null partial && all (`isInfixOf` errors) ["-:1:","-:2:"])
    putStrLn "host program: typed heater/fan/reference requests, source order, modal embedding and whole-file validation passed"
