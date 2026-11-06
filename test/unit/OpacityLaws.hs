-- Author: Carter Schonwald
module OpacityLaws (run) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf, isPrefixOf)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

run :: IO ()
run = do
    (control,_,controlErrors) <- probe "Fleetholm.IR" "target"
    unless (control == ExitSuccess) (fail ("public record positive control: " ++ controlErrors))
    forM_ protected $ \(name,fields) -> forM_ fields $ \field -> do
        (exit,_,errors) <- probe name field
        unless (exit /= ExitSuccess && "does not export record field" `isInfixOf` errors
                && field `isInfixOf` errors) (fail ("record-update boundary: " ++ name ++ "." ++ field ++ "\n" ++ errors))
    forM_ [0..31 :: Int] $ \variant -> do
        (exit,_,errors) <- readProcessWithExitCode "cabal"
            ["exec","--offline","--","ghc","-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/motion","-isrc/backend","-isrc/runtime","-isrc/host",
             "-DPROBE=" ++ show variant,"test/compile-fail/ConfigurationIdentityProbe.hs"] ""
        unless (if variant == 0 then exit == ExitSuccess
            else exit /= ExitSuccess && "Couldn't match" `isInfixOf` errors)
            (fail ("configuration identity role probe " ++ show variant ++ ": " ++ errors))
    putStrLn ("opacity: GHC rejects record updates through all " ++ show (sum (length . snd <$> protected))
        ++ " audited candidate accessors; public record positive control compiles")
    forM_ [0..15 :: Int] $ \variant -> do
        (exit,_,errors) <- readProcessWithExitCode "cabal"
            ["exec","--offline","--","ghc","-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/motion","-isrc/backend",
             "-DPROBE=" ++ show variant,"test/compile-fail/QueryIdentityProbe.hs"] ""
        unless (if variant == 0 then exit == ExitSuccess
            else exit /= ExitSuccess && "Couldn't match" `isInfixOf` errors)
            (fail ("query identity role probe " ++ show variant ++ ": " ++ errors))
    forM_ [0..10 :: Int] $ \variant -> do
        (exit,_,errors) <- readProcessWithExitCode "cabal"
            ["exec","--offline","--","ghc","-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/motion","-isrc/backend","-isrc/runtime",
             "-DPROBE=" ++ show variant,"test/compile-fail/TriggerOwnerIdentityProbe.hs"] ""
        unless (if variant == 0 then exit == ExitSuccess
            else exit /= ExitSuccess && "Couldn't match" `isInfixOf` errors)
            (fail ("trigger owner identity role probe " ++ show variant ++ ": " ++ errors))
  where
    probe name field = readProcessWithExitCode executable (prefix ++
        ["-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference",
         "-DPROBE_MODULE=" ++ name,"-DPROBE_FIELD=" ++ field,"test/compile-fail/RecordUpdateProbe.hs"]) ""
      where
        -- The connection modules also need the Cabal store's aeson/zlib packages.
        (executable,prefix) | "Fleetholm.Runtime.Klipper." `isPrefixOf` name
                            || "Fleetholm.Backend.Klipper." `isPrefixOf` name = ("cabal",["exec","--offline","--","ghc"])
                            | otherwise = ("ghc",[])
    protected =
        [ ("Fleetholm.Motion.Pressure.Advance",["halfWidth"])
        , ("Fleetholm.Motion.Junction",["segmentLength","unitDirection","cruiseAcceleration","segmentOf","constraintsOf"])
        , ("Fleetholm.Motion.Prepare",["preparedOf","constraintsOf"])
        , ("Fleetholm.Motion.Machine",["transformOf"])
        , ("Fleetholm.Motion.Trajectory",["phaseDurations","phaseStartTime","phaseDuration","phaseStartDistance","phaseStartSpeed","phaseAcceleration"])
        , ("Fleetholm.Motion.Envelope",["entrySquared","exitSquared","trajectory","reductions","resolved"])
        , ("Fleetholm.Motion.Compile",["offsetTime","startsAt","endsAt","startsFrom","endsAtPosition","profile","events","finalPosition","duration"])
        , ("Fleetholm.Runtime.Klipper.Connection",["failure"])
        , ("Fleetholm.Runtime.Klipper.Configure",["failure"])
        , ("Fleetholm.Runtime.Klipper.UART",["failure"])
        , ("Fleetholm.Runtime.Klipper.Query",["failure"])
        , ("Fleetholm.Runtime.Klipper.ADC",["failure","connectionState"])
        , ("Fleetholm.Runtime.Klipper.Trigger",["failure","withdrawn","startTick","initialExpiry"])
        , ("Fleetholm.Runtime.Klipper.Trigger.Protocol",["failure","payloads","ticket","startTick","initialExpiry"])
        , ("Fleetholm.Backend.Klipper.Query",["positionCount","reportedHoming","reportedNextClock","pinHigh"])
        , ("Fleetholm.Backend.Klipper.Endstop",["number"])
        , ("Fleetholm.Backend.Klipper.Trigger",["number","reasonCode","canTrigger","triggerReason","reportedClock"])
        , ("Fleetholm.Runtime.Link",["serviceMode"])
        , ("Fleetholm.Runtime.ClockTracking",["anchor","rates","bounds"])
        , ("Fleetholm.Runtime.ClockObservation",["lowerRate","upperRate","earliest","latest","reading","lower","upper"])
        , ("Fleetholm.Backend.Klipper.Configuration.Image",["bindings","configurationIdentity","creation","restart","objectId","signal"])
        , ("Fleetholm.Backend.Klipper.StepperSignal",["edge","pulse","driverMode","requestedDuration","durationEncoding","reason"])
        , ("Fleetholm.Backend.Klipper.TMCUART",["busNumber","bitTicks"])
        , ("Fleetholm.Backend.Klipper.Pin",["number"])
        , ("Fleetholm.Backend.Klipper.PWM",["number","cycleTicks","maximumDurationTicks"])
        , ("Fleetholm.Backend.Klipper.ADC",["number","sampleTicks","reportTicks","fullScale","nextClock","nominalStart","rawSum","ratio"])
        , ("Fleetholm.Driver.TMC2209",["addressNumber"])
        , ("Fleetholm.Runtime.Driver.TMC2209",["verifiedChopper"])
        ]
