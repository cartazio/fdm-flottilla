{-# LANGUAGE OverloadedStrings #-}
-- Counter correspondence tests use real query-owner transitions on pure forks.
-- Author: Carter Schonwald
module PositionReconciliation (run) where

import Control.Monad (forM_,unless)
import Data.Int (Int32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic (Report (..),Located (..),Span (..),Source (..))
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Klipper.Position qualified as Position
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Firmware qualified

data Linear
data Reversed
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: forall link device a. Dictionary.Dictionary -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run dictionary now connection metadata = do
    let loc = Span (Source "position.cfg" 1) 1 1
        spec name pin dir sense = Image.Stepper (Located loc name) (Located loc pin) (Located loc dir)
            Signal.ActiveHigh sense (Located loc (seconds (2/1000000)))
        build :: Image.Build device (Image.Binding Linear device,Image.Binding Reversed device)
        build = (,) <$> Image.stepper (spec "normal" "PA0" "PA1" Image.Normal)
            <*> Image.stepper (spec "reversed" "PA2" "PA3" Image.Reversed)
        Report _ compiled = Image.compile loc dictionary Stepper.RoundUpNominal (Config.identity 1) build
    image <- right compiled
    let (normal,reversed) = Image.bindings image
    exercise normal 1
    exercise reversed (-1)
  where
    exercise :: Image.Binding actuator device -> Int32 -> IO ()
    exercise binding sign = do
        profile <- right Sim.cartesian
        rate <- right (Dictionary.clockRate dictionary)
        tolerance <- right (Compression.maxEarlyTicks 0)
        let prototype = Sim.lowering profile
            lowering = Host.Lowering (Host.printOrigin prototype)
                (C.clock (Host.printOrigin prototype) (C.tickPosition 0) rate) (C.tick 0)
                (Host.crossingPrecision prototype) (Host.rounding prototype) (Host.compressionChoice prototype) tolerance
        let Host.Report _ compiled = Host.gcode (Sim.planner profile) Path.EndpointKnots "return.gcode"
                "G1 X1 F60\nG4 P20\nM400\nG1 X0\n"
        (program,_) <- right compiled
        output <- right (Host.channel lowering Path.MotorA (Sim.grid profile) (Steps.stepIndex 0) program)
        -- This is the nominal emitted schedule: source waits are obligations
        -- for execution, not changes to the command stream's encoded ticks.
        pulses <- Firmware.executeFrom (Host.anchorTick output)
            [command | Host.Device command <- Host.instructions output]
        stationary <- right (Host.channel lowering Path.MotorB (Sim.grid profile) (Steps.stepIndex 0) program)
        let queryTicks = C.tick (-1) : Host.endTick output : C.tick (C.tickCount (Host.endTick output)+1)
                : concat [[C.tick (C.tickCount at-1),at,C.tick (C.tickCount at+1)] | (_,at) <- pulses]
            oracle at = sum [case direction of Steps.Forward -> 1; Steps.Backward -> -1
                            | (direction,tick) <- pulses, tick <= at]
        forM_ queryTicks $ \at -> do
            check "historical index agrees with decoded pulses through return, dwell and source barrier"
                (Steps.stepCount (Host.scheduledIndexAt output at) == oracle at)
            check "a stationary channel retains its scheduled index"
                (Steps.stepCount (Host.scheduledIndexAt stationary at) == 0)
        forM_ [0,200,-200] $ \offset -> do
            before <- sample binding offset now
            expected <- right (Position.expect binding output before)
            forM_ [0,1,40,80] $ \count -> do
                after <- sample binding (offset+sign*count) (C.after (seconds 1) now)
                located <- right (Position.reconcileReading expected after)
                check "returning programs retain all prefix positions under counter translation and direction reversal"
                    (Steps.stepCount (Query.reading located) == toInteger count
                        && Query.issuedAt located == Query.issuedAt after && Query.receivedAt located == Query.receivedAt after)
            forM_ [-1,81] $ \count -> do
                after <- sample binding (offset+sign*count) (C.after (seconds 1) now)
                check "counter reconciliation rejects a position outside every compiled prefix"
                    (case Position.reconcileReading expected after of
                        Left problems -> Position.OutsideTrace (toInteger count) 0 80 `elem` problems
                        Right _ -> False)
            check "overlapping baseline/readback brackets do not establish observation order"
                (case Position.reconcileReading expected before of
                    Left problems -> any (\case Position.ObservationBeforeAnchor _ _ -> True; _ -> False) problems
                    Right _ -> False)
        pitch <- right (Steps.pitch (millimetres (1/80)))
        shifted <- right (Host.channel lowering Path.MotorA
            (Steps.grid pitch (millimetres (-1))) (Steps.stepIndex 80) program)
        forM_ queryTicks $ \at -> check "historical index respects a shifted grid-index origin"
            (Steps.stepCount (Host.scheduledIndexAt shifted at) == 80+oracle at)
        before <- sample binding 200 now
        after <- sample binding (200+sign*40) (C.after (seconds 1) now)
        expected <- right (Position.expect binding shifted before)
        located <- right (Position.reconcileReading expected after)
        check "host grid-index origin is independent of the firmware counter origin"
            (Steps.stepCount (Query.reading located) == 120)
        -- Codec-domain input validation, not an engineering travel scenario.
        invalid <- sample binding minBound now
        check "counter representation outside the biased firmware domain is not guessed into an epoch"
            (case Position.expect binding output invalid of
                Left problems -> any (\case Position.CounterDomain _ _ -> True; _ -> False) problems
                Right _ -> False)
        nearBoundary <- sample binding (sign*(1073741824-40)) now
        check "firmware-domain validation checks an excursion even when the endpoint returns inside"
            (case Position.expect binding output nearBoundary of
                Left problems -> any (\case Position.CounterDomain _ _ -> True; _ -> False) problems
                Right _ -> False)
    sample :: Image.Binding actuator device -> Int32 -> C.Instant C.Host
        -> IO (Query.Sample (Codec.Position actuator device))
    sample binding count at = do
        owner <- right (Query.begin (Codec.StepperPosition (Image.objectId binding)) metadata at
            (C.after (seconds 5) at) connection)
        let (issued,writing) = Query.run owner (Query.service at Replay.Contiguous)
        output <- right issued >>= \case Link.Emit value -> pure value; other -> fail (show other)
        (frame,_) <- right (W.decodeFrame (Link.bytes output))
        payload <- right (W.payload (W.encodeInt32 W.NativeBits 17
            <> W.encodeWord32 W.NativeBits (fromIntegral (Command.objectIdValue (Image.objectId binding)))
            <> W.encodeInt32 W.NativeBits count))
        let receivedAt = C.after (seconds (1/100)) at
            (received,answered) = Query.run writing (Query.receive receivedAt
                (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) payload)))
        _ <- right received
        let (completed,finished) = Query.run answered (Query.complete receivedAt (Link.identifier output) Link.Submitted)
        _ <- right completed
        maybe (fail "counter sample did not settle") pure (Query.result finished)
