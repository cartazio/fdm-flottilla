{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Preload (run) where

import Control.Monad (forM_,unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Host.Klipper.Search qualified as Search
import Fleetholm.Backend.Klipper.Endstop qualified as Endstop
import Fleetholm.Backend.Klipper.Trigger qualified as TriggerCodec
import Fleetholm.Runtime.Klipper.Trigger qualified as Trigger
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.JointPath qualified as J
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Runtime.ClockObservation qualified as Observation
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

data LinearMotor
data RotaryMotor
data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    dictionary <- B.readFile "test/fixtures/protocol/stepper-dictionary.json" >>= right . Dictionary.parse
    let loc = Span (Source "preload.cfg" 1) 1 1
        spec name step direction = Image.Stepper (Located loc name) (Located loc step) (Located loc direction)
            Signal.ActiveHigh Image.Normal (Located loc (seconds (2/1000000)))
        build = (,) <$> Image.stepper (spec "linear" "PA0" "PA1") <*> Image.stepper (spec "rotary" "PA2" "PA3")
        Report _ linked = Image.compile loc dictionary Stepper.RoundUpNominal (Config.identity 42) build
    image <- right linked
    let (linear,rotary) = Image.bindings image :: (Image.Binding LinearMotor Device,Image.Binding RotaryMotor Device)
    profile <- right Sim.cartesian
    rate <- right (C.rate 1000000)
    tolerance <- right (Compression.maxEarlyTicks 0)
    let prototype = Sim.lowering profile
        lowering = Host.Lowering (Host.printOrigin prototype)
            (C.clock (C.printTime (seconds 1)) (C.tickPosition 2000000) rate) (C.tick 2000000)
            (Host.crossingPrecision prototype) (Host.rounding prototype) (Host.compressionChoice prototype) tolerance
        curve units = Steps.polynomialPhase (seconds 2) (units <$> (0 :| [0,3/5,-2/5]))
    linearPhase <- right (curve millimetres)
    rotaryPhase <- right (Steps.polynomialPhase (seconds 3) (radians <$> (0 :| [0,3/5,-2/5])))
    linearPath <- right (J.admit J.Linear
        (J.Limits (millimetres 0) (millimetres (1/5)) (millimetresPerSecond 1) (millimetresPerSecondSquared 1))
        (J.Boundaries (millimetresPerSecond 0) (millimetresPerSecond 0)) (linearPhase :| []))
    rotaryPath <- right (J.admit J.Rotary
        (J.Limits (radians 0) (radians (1/5)) (radiansPerSecond 1) (radiansPerSecondSquared 1))
        (J.Boundaries (radiansPerSecond 0) (radiansPerSecond 0)) (rotaryPhase :| []))
    linearPitch <- right (Steps.pitch (millimetres (1/100)))
    rotaryPitch <- right (Steps.pitch (radians (1/100)))
    linearOutput <- right (Host.jointChannel lowering () (Steps.grid linearPitch (millimetres 0)) (Steps.stepIndex 0) linearPath)
    rotaryOutput <- right (Host.jointChannel lowering () (Steps.grid rotaryPitch (radians 0)) (Steps.stepIndex 0) rotaryPath)
    let channels = Preload.channel linear linearOutput :| [Preload.channel rotary rotaryOutput]
        moves = length [() | Host.Run _ <- Host.events linearOutput] + length [() | Host.Run _ <- Host.events rotaryOutput]
        bytes = [Image.encode linear command | Host.Device command <- Host.instructions linearOutput]
            ++ [Image.encode rotary command | Host.Device command <- Host.instructions rotaryOutput]
    batch <- right (Preload.assemble (fromIntegral moves) channels)
    check "heterogeneous preload retains the latest channel's complete timeline"
        (Host.endTick linearOutput == C.tick 4000000 && Host.endTick rotaryOutput == C.tick 5000000
            && Preload.endTick batch == C.tick 5000000)
    permuted <- right (Preload.assemble (fromIntegral moves)
        (Preload.channel rotary rotaryOutput :| [Preload.channel linear linearOutput]))
    check "batch end is independent of publication order"
        (Preload.endTick permuted == Preload.endTick batch && Preload.earliestStart permuted == Preload.earliestStart batch)
    check "heterogeneous preload preserves each channel's complete command stream"
        (map W.payloadBytes (Preload.frames batch) == bytes && Preload.moveCount batch == moves
            && Preload.earliestStart batch == C.tick 2000000 && moves > 0)
    check "the shared pool admits equality and rejects one slot less"
        (isLeft (Preload.assemble (fromIntegral (moves-1)) channels))
    check "two independently typed channels cannot claim the same firmware object"
        (case Preload.assemble 64 (Preload.channel linear linearOutput :| [Preload.channel linear linearOutput]) of
            Left faults -> Preload.DuplicateObject (Command.objectIdValue (Image.objectId linear)) `elem` faults
            Right _ -> False)
    let Host.Report _ source = Host.gcode (Sim.planner profile) Path.EndpointKnots "barrier.gcode" "G1 X0.2 F60\nM400\n"
    (plan,_) <- right source
    barrierOutput <- right (Host.channel lowering Path.MotorA (Sim.grid profile) (Steps.stepIndex 0) plan)
    check "barriers and resource faults accumulate instead of dropping the barrier"
        (case Preload.assemble 0 (Preload.channel linear barrierOutput :| []) of
            Left faults -> any (\case Preload.SourceBarrier _ _ -> True; _ -> False) faults
                && any (\case Preload.InsufficientMoves _ _ -> True; _ -> False) faults
            Right _ -> False)
    let Host.Report _ stationarySource = Host.gcode (Sim.planner profile) Path.EndpointKnots "stationary.gcode" "G4 P250.0005\n"
    (stationaryPlan,_) <- right stationarySource
    stationary <- right (Host.channel lowering Path.MotorZ (Sim.grid profile) (Steps.stepIndex 0) stationaryPlan)
    stationaryBatch <- right (Preload.assemble 0 (Preload.channel linear stationary :| []))
    check "a stationary program retains its fractional-tick dwell through publication"
        (null (Host.events stationary) && Host.endTick stationary == C.tick 2250001
            && Preload.endTick stationaryBatch == C.tick 2250001 && Preload.moveCount stationaryBatch == 0)
    let Host.Report _ dwellSource = Host.gcode (Sim.planner profile) Path.EndpointKnots "trailing-dwell.gcode"
            "G1 X0.2 F60\nG4 P250\n"
    (dwellPlan,_) <- right dwellSource
    dwellOutput <- right (Host.channel lowering Path.MotorA (Sim.grid profile) (Steps.stepIndex 0) dwellPlan)
    let scheduledEnd = C.ceilingTick (C.toTicks (Host.deviceClock lowering) (Steps.time (Host.finalCursor dwellOutput)))
        finalPulses = [Compression.lastTick (Compression.anchor chunk) (Compression.command chunk)
            | Host.Run chunk <- Host.events dwellOutput]
    check "trailing dwell survives after the final encoded pulse"
        (not (null finalPulses) && all (< Host.endTick dwellOutput) finalPulses && Host.endTick dwellOutput == scheduledEnd)
    let wrappedLowering = lowering {Host.initialTick=C.tick 4294967000,
            Host.deviceClock=C.clock (Host.printOrigin lowering) (C.tickPosition 4294967000) rate}
    wrappedOutput <- right (Host.jointChannel wrappedLowering () (Steps.grid linearPitch (millimetres 0)) (Steps.stepIndex 0) linearPath)
    check "a compiled end bound retains its counter epoch"
        (Host.endTick wrappedOutput == C.tick 4296967000
            && all (<= Host.endTick wrappedOutput)
                [Compression.lastTick (Compression.anchor chunk) (Compression.command chunk)
                    | Host.Run chunk <- Host.events wrappedOutput])
    band <- right (Observation.rateBand rate rate)
    observed <- right (Observation.observation (C.hostTime (seconds 0)) (C.hostTime (seconds 0))
        (C.tickPosition 0) (C.tickPosition 0))
    let tracked = Tracking.begin band observed
        now = C.hostTime (seconds 0)
        deadline = C.hostTime (seconds 1)
    _ <- right (Preload.admit now deadline tracked batch)
    let stopAt = Tracking.pastTick tracked (Preload.endTick batch)
    sampling <- right (Endstop.sampling 10 4 100 False)
    schedule <- right (Trigger.schedule (Preload.earliestStart batch) 100000 1000000)
    let motor = Trigger.motor . Image.objectId
        trigger = Trigger.Plan (TriggerCodec.group 3) (Trigger.OnEndstop (Endstop.input 2) sampling)
            (motor linear :| [motor rotary]) schedule
        options = Search.Options deadline (C.hostTime (seconds 7)) Replay.Contiguous
    _ <- right (Search.admit now options tracked batch trigger)
    _ <- right (Search.admit now options tracked permuted trigger)
    _ <- right (Search.admit now options tracked stationaryBatch trigger {Trigger.motors=motor linear :| []})
    check "search rejects a missing rotary stop attachment"
        (case Search.admit now options tracked batch trigger {Trigger.motors=motor linear :| []} of
            Left faults -> any (\case Search.MotorMismatch _ _ -> True; _ -> False) faults
            Right _ -> False)
    check "search includes stationary channels in attachment checks"
        (isLeft (Search.admit now options tracked stationaryBatch trigger))
    late <- right (Trigger.schedule (C.tick 2000001) 100000 1000000)
    check "search accumulates independent motor, sampling and cleanup-budget errors"
        (case Search.admit now options {Search.finishBy=stopAt} tracked batch
                trigger {Trigger.motors=motor linear :| [],Trigger.timing=late} of
            Left faults -> any (\case Search.MotorMismatch _ _ -> True; _ -> False) faults
                && any (\case Search.MonitoringAfterMotion _ _ -> True; _ -> False) faults
                && any (\case Search.NoCleanupBudget _ _ -> True; _ -> False) faults
            Right _ -> False)
    afterSearch <- right (Tracking.predict tracked stopAt)
    check "a search cutoff composes with the retained batch end"
        (C.floorTick (Observation.lower afterSearch) > Preload.endTick batch)
    start <- right (Preload.startAfter tracked deadline)
    check "placement is strictly after an integral upper clock bound" (start == C.tick 1000001)
    check "preload deadline must precede every reset anchor"
        (isLeft (Preload.admit now (C.hostTime (seconds 2)) tracked batch))
    check "expired publication budgets cannot start" (isLeft (Preload.admit now now tracked batch))
    -- Firmware compares 32-bit clocks by signed subtraction. Even a future
    -- unwrapped time is unusable if the first scheduled step aliases the past.
    let farLowering = lowering {Host.initialTick=C.tick 2147483648,
            Host.deviceClock=C.clock (C.printTime (seconds 1)) (C.tickPosition 2147483648) rate}
    farOutput <- right (Host.jointChannel farLowering () (Steps.grid linearPitch (millimetres 0)) (Steps.stepIndex 0) linearPath)
    farBatch <- right (Preload.assemble 64 (Preload.channel linear farOutput :| []))
    check "a first timer beyond the signed firmware horizon is rejected"
        (case Preload.admit now deadline tracked farBatch of
            Left faults -> any (\case Preload.TimerHorizon _ _ _ -> True; _ -> False) faults
            Right _ -> False)
    firstFar <- case [C.tickCount (Compression.anchor chunk)
            + Compression.intervalTicks (Compression.command chunk) | Host.Run chunk <- Host.events farOutput] of
        at:_ -> pure at
        [] -> fail "the timer-horizon witness needs a scheduled step"
    let fractionalCounter = fromInteger (firstFar-2147483648) + 1/2
    fractional <- right (Observation.observation now now
        (C.tickPosition fractionalCounter) (C.tickPosition fractionalCounter))
    check "preload timer admission respects the floor counter at a fractional clock bound"
        (case Preload.admit now deadline (Tracking.begin band fractional) farBatch of
            Left faults -> any (\case Preload.TimerHorizon _ _ _ -> True; _ -> False) faults
            Right _ -> False)
    let runs = [chunk | Host.Run chunk <- Host.events linearOutput]
    check "preload resource demand counts run allocations, not pulses"
        (sum (map (Compression.pulseCount . Compression.command) runs) == 20)
    forM_ [0..16 :: Int] $ \variant -> do
        (status,_,errors) <- readProcessWithExitCode "cabal"
            ["exec","--offline","--","ghc","-v0","-fno-code","-XGHC2024",
             "-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-isrc/host",
             "-DPROBE=" ++ show variant,"test/compile-fail/PreloadIdentityProbe.hs"] ""
        check ("preload identity probe " ++ show variant ++ ": " ++ errors)
            (if variant == 0 then status == ExitSuccess else status /= ExitSuccess
                && (if variant `elem` [5,6,8,13,16] then "does not export record field" else "Couldn't match") `isInfixOf` errors)
    putStrLn "preload: heterogeneous channels, retained dwell/end bounds, shared move admission, barriers, duplicate objects, strict clock placement and timer horizon passed"
