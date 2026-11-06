{-# LANGUAGE OverloadedStrings #-}
-- Finite compiled motion over real I/O; no physical execution claim.
-- Author: Carter Schonwald
module BufferedMotion (Motor, publish, Peer, initial, accept, verify, positionAt) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.Int (Int32)
import Data.Text qualified as Text
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.ClockObservation qualified as Observation
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Transport.Handle qualified as Port
import Firmware qualified
import FixtureClock qualified

data Motor
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

publish :: Image.Binding Motor device -> Tracking.Tracker device
    -> Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (Connection.Session link device (Either Configure.Attempt ()),C.Instant C.Host,C.Tick device)
publish binding tracked connection = do
    profile <- liftIO (right Sim.cartesian)
    let Host.Report _ compiled = Host.gcode (Sim.planner profile) Path.EndpointKnots "pipe-motion.gcode"
            (Text.concat (replicate 4 "G1 X0.2 F60\nG1 X0\n"))
    (plan,_) <- liftIO (right compiled)
    dictionary <- liftIO (maybe (fail "motion needs the acquired dictionary") pure (Connection.dictionary connection))
    rate <- liftIO (right (Dictionary.clockRate dictionary))
    plannedAt <- Port.now
    let deadline = C.after (seconds 5) plannedAt
    reachable <- liftIO (right (Tracking.predict tracked deadline))
    tolerance <- liftIO (right (Compression.maxEarlyTicks 0))
    -- Every admitted clock is still below this integer tick at the deadline.
    -- Strictness matters when the upper bound itself is integral: ceiling alone
    -- would permit the start at the deadline. No sample midpoint is selected.
    let firstTick = C.tick (C.tickCount (C.floorTick (Observation.upper reachable)) + 1)
        prototype = Sim.lowering profile
        lowering = Host.Lowering (C.printTime (seconds 0))
            (C.clock (C.printTime (seconds 0)) (C.tickPosition (fromInteger (C.tickCount firstTick))) rate)
            firstTick (Host.crossingPrecision prototype) (Host.rounding prototype) (Host.compressionChoice prototype) tolerance
    output <- liftIO (right (Host.channel lowering Path.MotorA (Sim.grid profile) (Steps.stepIndex 0) plan))
    commands <- liftIO (traverse (\case Host.Device command -> pure command; Host.WaitUntil _ -> fail "finite preload cannot consume barriers") (Host.instructions output))
    let moves = length [() | Command.QueueSteps _ <- commands]
    liftIO (check "compiled preload fits the previously verified 64 move slots and crosses frame sequence wrap"
        (moves <= 64 && length commands > 16))
    bodies <- liftIO (traverse (right . W.payload . Image.encode binding) commands)
    let outbox = foldl' (\q body -> Outbox.enqueue body [] (Right ()) q) Outbox.empty bodies
    count <- liftIO (newIORef (0 :: Int))
    let observe (Connection.LinkNotice (Link.Accepted _ _)) = liftIO (modifyIORef' count (+1))
        observe _ = pure ()
    now <- Port.now
    owner <- liftIO (right (Publish.begin now outbox connection))
    outcome <- Run.publish (Run.Options deadline Replay.Contiguous) observe owner
    case outcome of
        Run.Stopped problem _ -> liftIO (fail (show problem))
        Run.Completed () finished -> do
            accepted <- liftIO (readIORef count)
            liftIO (check "each compiled frame is acknowledged once despite lost ACK" (accepted == length commands))
            released <- liftIO (maybe (fail "accepted batch did not release") pure (Publish.release finished))
            pure (released,deadline,firstTick)

data Peer device = Peer !(Maybe (C.Tick device)) [Command.Command Motor device] !Bool
initial :: Peer device
initial = Peer Nothing [] False

-- Commanded pulse count at a fixture timer coordinate, not a mechanical sensor.
positionAt :: C.Tick device -> Peer device -> IO Int32
positionAt _ (Peer Nothing _ _) = pure 0
positionAt now (Peer (Just epoch) reversed _) = do
    pulses <- Firmware.executeFrom epoch (reverse reversed)
    pure (sum [case direction of Steps.Forward -> 1; Steps.Backward -> -1
        | (direction,at) <- pulses, at <= now])

-- This peer uses fixed fixture schemas and consumes only the bytes received.
-- Its reconstruction has no access to the compiler's chunks or expected ticks.
accept :: B.ByteString -> Peer device -> IO (Peer device,Bool)
accept body (Peer epoch commands lost) = do
    tags <- right (Command.tags (Command.tag (-32)) (Command.tag 42) (Command.tag 320))
    (command,rest) <- right (Command.decode tags (Command.objectId 1) body)
    check "motion frame contains one complete command for the allocated stepper" (B.null rest)
    anchor <- case command of
        Command.ResetClock low -> do
            check "preload resets the initially idle stepper exactly once" (case epoch of Nothing -> True; _ -> False)
            now <- FixtureClock.sample
            let lifted = C.nearestRepresentative now low
            check "fixture receives its initialization before the declared start" (lifted > now)
            pure (Just lifted)
        _ -> maybe (fail "motion before clock initialization") (pure . Just) epoch
    let dropAck = case command of Command.QueueSteps _ -> not lost; _ -> False
    pure (Peer anchor (command:commands) (lost || dropAck),dropAck)

-- A subsequent ordinary uptime query asks the fixture to check the complete
-- received batch. This is a test assertion, not an extra firmware command.
verify :: Peer device -> IO ()
verify (Peer Nothing _ _) = pure ()
verify (Peer (Just epoch) reversed lost) = do
    receivedAt <- FixtureClock.sample
    check "peer received the complete preload before its sample-derived start" (receivedAt < epoch)
    pulses <- Firmware.executeFrom epoch (reverse reversed)
    let positions = scanl (\p (direction,_) -> p + case direction of Steps.Forward -> 1; Steps.Backward -> -1) (0 :: Int) pulses
        ticks = map snd pulses
    check "peer reconstructs four 0.2 mm out-and-back motions at 80 steps/mm"
        (length pulses == 128 && minimum positions == 0 && maximum positions == 16 && last positions == 0
            && and (zipWith (<) (epoch:ticks) ticks) && lost)
