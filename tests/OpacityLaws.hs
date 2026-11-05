-- Author: Carter Schonwald
module OpacityLaws (run) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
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
    putStrLn ("opacity: GHC rejects record updates through all " ++ show (sum (length . snd <$> protected))
        ++ " audited candidate accessors; public record positive control compiles")
  where
    probe name field = readProcessWithExitCode "ghc"
        ["-v0","-fno-code","-XGHC2024","-iexperiments","-isrc",
         "-DPROBE_MODULE=" ++ name,"-DPROBE_FIELD=" ++ field,"tests/compile-fail/RecordUpdateProbe.hs"] ""
    protected =
        [ ("Candidate.PressureAdvance",["halfWidth"])
        , ("Candidate.Junction",["segmentLength","unitDirection","cruiseAcceleration","segmentOf","constraintsOf"])
        , ("Candidate.Motion",["preparedOf","constraintsOf"])
        , ("Candidate.Machine",["transformOf"])
        , ("Candidate.Trajectory",["phaseDurations","phaseStartTime","phaseDuration","phaseStartDistance","phaseStartSpeed","phaseAcceleration"])
        , ("Candidate.Envelope",["entrySquared","exitSquared","trajectory","reductions","resolved"])
        , ("Candidate.Compile",["offsetTime","startsAt","endsAt","startsFrom","endsAtPosition","profile","events","finalPosition","duration"])
        ]
