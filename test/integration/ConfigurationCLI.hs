-- Author: Carter Schonwald
module ConfigurationCLI (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.List (isInfixOf, isPrefixOf)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as Clock
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Motion.Steps qualified as Steps
import Firmware qualified
import Numeric (readHex)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

run :: IO ()
run = do
    profile <- either fail pure Sim.cartesian
    let config = "examples/demo-machine.cfg"
        source = "G1 X1 Y0.5 Z0.01 E0.02 F60\n"
        compile compensated file input = readProcessWithExitCode "fleetholm"
            (["compile-demo"] ++ ["--compensated" | compensated] ++ ["--config",file,"-"]) input
        channels = [("A",0),("B",1),("Z",2),("E",3)]
        decode output (label,oid) = do
            commands <- traverse (\line -> case words line of
                ["command",_,printedOid,encoded] -> do
                    check "configured CLI keeps each motor's object identity" (printedOid == show oid)
                    bytes <- hexBytes encoded
                    (command,rest) <- either (fail . show) pure (Command.decode (Sim.tags profile) (Command.objectId oid) bytes)
                    check "configured CLI emits whole firmware commands" (B.null rest)
                    pure command
                _ -> fail "malformed command listing")
                (filter (isPrefixOf ("command " ++ label ++ " ")) (lines output))
            Firmware.execute commands
        signed pulses = sum [if direction == Steps.Forward then 1 else -1 :: Int | (direction,_) <- pulses]
    (status,nominal,diagnostics) <- compile False config source
    check ("configured CLI succeeds: " ++ diagnostics) (status == ExitSuccess)
    check "configured CLI describes its synthetic runtime assumptions"
        ("profile configured nominal 1000000-Hz synthetic-device assumed-homed extrusion-permitted" `isPrefixOf` nominal)
    nominalPulses <- traverse (decode nominal) channels
    check "configured Cartesian channels use their individual pitches" (map signed nominalPulses == [80,80,4,8])
    (coreStatus,corexy,coreDiagnostics) <- compile False "test/fixtures/configuration/demo-corexy.cfg" source
    check ("configured CoreXY CLI succeeds: " ++ coreDiagnostics) (coreStatus == ExitSuccess)
    corePulses <- traverse (decode corexy) channels
    check "configured CoreXY mapping and unequal actuator pitches compose" (map signed corePulses == [120,80,4,8])
    (baseStatus,baseCompensated,_) <- compile True "test/fixtures/configuration/demo-corexy.cfg" source
    (spatialStatus,spatialCompensated,spatialErrors) <- compile True "test/fixtures/configuration/demo-shaper.cfg" source
    check ("configured spatial shaping succeeds: " ++ spatialErrors) (baseStatus == ExitSuccess && spatialStatus == ExitSuccess)
    basePulses <- traverse (decode baseCompensated) channels
    spatialPulses <- traverse (decode spatialCompensated) channels
    check "slow shaped motion can leave some motor crossings unchanged"
        (map signed spatialPulses == [120,80,4,8]
            && zipWith (/=) spatialPulses basePulses == [True,False,False,False])
    -- At the slow feed, B's first/last crossings lie outside shaping's transient.
    -- Raise the feed so both CoreXY grids observe the changed Cartesian X law.
    let fastSource = "G1 X1 Y0.5 Z0.01 E0.02 F600\n"
    (fastBaseStatus,fastBase,_) <- compile True "test/fixtures/configuration/demo-corexy.cfg" fastSource
    (fastShapedStatus,fastShaped,fastErrors) <- compile True "test/fixtures/configuration/demo-shaper.cfg" fastSource
    check ("faster configured shaping succeeds: " ++ fastErrors) (fastBaseStatus == ExitSuccess && fastShapedStatus == ExitSuccess)
    fastBasePulses <- traverse (decode fastBase) channels
    fastShapedPulses <- traverse (decode fastShaped) channels
    check "Cartesian X shaping reaches both CoreXY motors before their distinct grids"
        (map signed fastShapedPulses == [120,80,4,8]
            && and (take 2 (zipWith (/=) fastShapedPulses fastBasePulses)))
    (nominalStatus,spatialNominal,_) <- compile False "test/fixtures/configuration/demo-shaper.cfg" source
    check "nominal mode remains explicit when spatial shaping is configured"
        (nominalStatus == ExitSuccess && spatialNominal == corexy)
    (plainStatus,plain,_) <- compile False config "G1 X1 E0.02 F600\n"
    (shapedStatus,shaped,shapedDiagnostics) <- compile True config "G1 X1 E0.02 F600\n"
    check ("configured pressure CLI succeeds: " ++ shapedDiagnostics) (plainStatus == ExitSuccess && shapedStatus == ExitSuccess)
    plainE <- decode plain ("E",3)
    shapedE <- decode shaped ("E",3)
    check "configured pressure changes the actual extrusion pulses without changing the endpoint"
        (plainE /= shapedE && any ((== Steps.Backward) . fst) shapedE && signed shapedE == 8)
    plainA <- decode plain ("A",0)
    shapedA <- decode shaped ("A",0)
    check "configured compensation uses identity spatial shaping with the shared pressure lead"
        (map fst plainA == map fst shapedA
            && map (Clock.tickCount . snd) shapedA == map ((+ 20000) . Clock.tickCount . snd) plainA)
    forM_ [(config,"G1 X236 F600\n"), (config,"G1 X1\nG1 X1.2.3\n"),
        ("test/fixtures/configuration/machine.cfg",source)] $ \(file,input) -> do
        (failed,output,errors) <- compile False file input
        check "configuration and G-code failures publish no partial listing"
            (failed /= ExitSuccess && null output && not (null errors))
    (missingStatus,missingOutput,missingErrors) <- compile False "test/fixtures/configuration/machine.cfg" source
    check "missing configured motor pitch is a located diagnostic"
        (missingStatus /= ExitSuccess && null missingOutput && "missing-option" `isInfixOf` missingErrors
            && "rotation_distance" `isInfixOf` missingErrors)
    putStrLn "configuration CLI: Cartesian/CoreXY, per-motor pitches, pressure support and atomic output passed"

hexBytes :: String -> IO B.ByteString
hexBytes = fmap B.pack . go
  where
    go [] = pure []
    go (a:b:rest) = case readHex [a,b] of
        [(byte,"")] -> (byte :) <$> go rest
        _ -> fail "invalid hexadecimal firmware byte"
    go _ = fail "incomplete hexadecimal firmware byte"
