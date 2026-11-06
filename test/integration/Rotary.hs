-- Author: Carter Schonwald
module Rotary (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Motion.Steps qualified as S
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

data RotaryMotor
data Device

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    pitch <- right (S.pitch (radians (1/100)))
    precision <- right (S.precision (seconds (1/1000000000000)))
    let grid = S.grid pitch (radians 0) :: S.Grid PlaneAngle RotaryMotor
        origin = C.printTime (seconds 1)
    initial <- right (S.start grid (S.stepIndex 0) origin (radians 0))
    outward <- right (S.polynomialPhase (seconds 2) (radians <$> (0 :| [0,3/5,-2/5])))
    hold <- right (S.polynomialPhase (seconds (1/4)) (radians (1/5) :| []))
    inward <- right (S.polynomialPhase (seconds 2) (radians <$> (1/5 :| [0,-3/5,2/5])))
    (forward,atEnd) <- right (S.advancePolynomial precision outward initial)
    (stationary,afterHold) <- right (S.advancePolynomial precision hold atEnd)
    (backward,final) <- right (S.advancePolynomial precision inward afterHold)
    check "rotary cubic reaches 0.2 rad in 20 forward steps"
        (length forward == 20 && all ((== S.Forward) . S.direction) forward
            && S.index atEnd == S.stepIndex 20 && S.position atEnd == radians (1/5))
    check "rotary dwell advances time without pulses" (null stationary
        && S.time afterHold == C.after (seconds (1/4)) (S.time atEnd))
    check "rotary return has 20 backward steps and restores its cell"
        (length backward == 20 && all ((== S.Backward) . S.direction) backward
            && S.index final == S.stepIndex 0 && S.position final == radians 0
            && S.time final == C.after (seconds (17/4)) origin)
    -- A different physical coordinate with the same normalized grid curve
    -- must produce the same pulse trace. This tests the unit-cancelling boundary.
    linearPitch <- right (S.pitch (millimetres (1/80)))
    linearStart <- right (S.start (S.grid linearPitch (millimetres 0))
        (S.stepIndex 0) origin (millimetres 0))
    linearPhase <- right (S.polynomialPhase (seconds 2) (millimetres <$> (0 :| [0,3/4,-1/2])))
    (linearCrossings,_) <- right (S.advancePolynomial precision linearPhase linearStart)
    let trace = map (\crossing -> (S.direction crossing,S.stepCount (S.destination crossing),
            S.earliest crossing,S.latest crossing))
    check "linear and rotary curves with equal grid normalization have equal pulse traces"
        (trace forward == trace linearCrossings)
    rate <- right (C.rate 1000000)
    let clock = C.clock (C.printTime (seconds 0)) (C.tickPosition 0) rate :: C.Clock C.Print Device
    requests <- traverse (right . P.quantize P.NearestTiesUp clock) (forward ++ backward)
    tolerance <- right (K.maxEarlyTicks 0)
    chunks <- right (K.compress K.LatestEnd tolerance (C.tick 0) requests)
    tags <- right (Command.tags (Command.tag 1) (Command.tag 2) (Command.tag 3))
    let oid = Command.objectId 4 :: Command.ObjectId RotaryMotor Device
    decoded <- traverse (\chunk -> do
        let command = Command.QueueSteps (K.command chunk)
            bytes = Command.encode Wire.NativeBits tags oid command
        (parsed,rest) <- right (Command.decode tags oid bytes)
        check "rotary run survives firmware encoding" (parsed == command && B.null rest)
        case parsed of
            Command.QueueSteps encodedRun -> pure (map (K.direction chunk,) (NE.toList (K.expand (K.anchor chunk) encodedRun)))
            _ -> fail "decoded rotary queue changed command kind") chunks
    check "decoded firmware runs preserve every rotary pulse direction and tick"
        (concat decoded == map (\request -> (P.direction request,P.atTick request)) requests)
    forM_ [S.Forward,S.Backward] $ \direction -> do
        let command = Command.SetDirection direction
        (parsed,rest) <- right (Command.decode tags oid (Command.encode Wire.NativeBits tags oid command))
        check "rotary direction survives firmware encoding" (parsed == command && B.null rest)
    (control,_,errors) <- probe []
    check ("rotary grid compile control: " ++ errors) (control == ExitSuccess)
    forM_ ["MIXED_START","MIXED_PHASE","COERCE_GRID","COERCE_CROSSING"] $ \mode -> do
        (status,_,diagnostic) <- probe ["-D" ++ mode]
        check ("coordinate units reject " ++ mode ++ ": " ++ diagnostic)
            (status /= ExitSuccess && "Couldn't match" `isInfixOf` diagnostic)
    putStrLn "rotary integration: cubic/dwell/return through step grids, ticks, compression and firmware bytes; coordinate type probes passed"
  where
    probe flags = readProcessWithExitCode "ghc"
        (["-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/motion"]
            ++ flags ++ ["test/compile-fail/StepCoordinateProbe.hs"]) ""
