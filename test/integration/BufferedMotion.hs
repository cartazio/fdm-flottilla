{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GADTs #-}
-- Finite compiled motion over real I/O; no physical execution claim.
-- Author: Carter Schonwald
module BufferedMotion (Motor, Axis, axis, prepare, prepareAxes, preparePlan, prepareLowering, publish, Peer, initial, accept, verify, positionAt, pulseAt, halt, requireHalted) where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text qualified as Text
import Data.Word (Word8,Word16)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as C
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Transport.Handle qualified as Port
import Firmware qualified
import FixtureClock qualified

data Motor
data Axis device where
    Axis :: Path.Channel -> Image.Binding actuator device -> Axis device
axis :: Path.Channel -> Image.Binding actuator device -> Axis device
axis = Axis
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

publish :: Image.Binding Motor device -> Word16 -> Tracking.Tracker device
    -> Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (Connection.Session link device (Either Configure.Attempt ()),C.Instant C.Host,C.Tick device)
publish binding available tracked connection = do
    plannedAt <- Port.now
    let deadline = C.after (seconds 5) plannedAt
    batch <- prepare (Text.concat (replicate 4 "G1 X0.2 F60\nG1 X0\n"))
        binding available tracked deadline connection
    liftIO (check "compiled preload fits verified move capacity and crosses frame sequence wrap"
        (Preload.moveCount batch <= fromIntegral available && length (Preload.frames batch) > 16))
    count <- liftIO (newIORef (0 :: Int))
    let observe (Connection.LinkNotice (Link.Accepted _ _)) = liftIO (modifyIORef' count (+1))
        observe _ = pure ()
    started <- Preload.publish deadline Replay.Contiguous tracked observe (Right ()) batch connection
    outcome <- liftIO (right started)
    case outcome of
        Run.Stopped problem _ -> liftIO (fail (show problem))
        Run.Completed () finished -> do
            accepted <- liftIO (readIORef count)
            liftIO (check "each compiled frame is acknowledged once despite lost ACK" (accepted == length (Preload.frames batch)))
            released <- liftIO (maybe (fail "accepted batch did not release") pure (Publish.release finished))
            pure (released,deadline,Preload.earliestStart batch)

prepare :: Text.Text -> Image.Binding actuator device -> Word16 -> Tracking.Tracker device
    -> C.Instant C.Host -> Connection.Session link device a -> Port.Transport link (Preload.Batch device)
prepare source binding = prepareAxes source (axis Path.MotorA binding :| [])
prepareAxes :: Text.Text -> NonEmpty (Axis device) -> Word16 -> Tracking.Tracker device
    -> C.Instant C.Host -> Connection.Session link device a -> Port.Transport link (Preload.Batch device)
prepareAxes source axes available tracked deadline connection = do
    (profile,lowering,plan) <- preparePlan source tracked deadline connection
    channels <- liftIO (right (traverse (\(Axis selected binding) -> Preload.channel binding <$>
        Host.channel lowering selected (Sim.grid profile) (Steps.stepIndex 0) plan) axes))
    liftIO (right (Preload.assemble available channels))

preparePlan :: Text.Text -> Tracking.Tracker device -> C.Instant C.Host -> Connection.Session link device a
    -> Port.Transport link (Sim.Profile,Host.Lowering device,Host.Plan)
preparePlan source tracked deadline connection = do
    (profile,lowering) <- prepareLowering tracked deadline connection
    let Host.Report _ compiled = Host.gcode (Sim.planner profile) Path.EndpointKnots "pipe-motion.gcode"
            source
    (plan,_) <- liftIO (right compiled)
    pure (profile,lowering,plan)

prepareLowering :: Tracking.Tracker device -> C.Instant C.Host -> Connection.Session link device a
    -> Port.Transport link (Sim.Profile,Host.Lowering device)
prepareLowering tracked deadline connection = do
    profile <- liftIO (right Sim.cartesian)
    dictionary <- liftIO (maybe (fail "motion needs the acquired dictionary") pure (Connection.dictionary connection))
    rate <- liftIO (right (Dictionary.clockRate dictionary))
    firstTick <- liftIO (right (Preload.startAfter tracked deadline))
    tolerance <- liftIO (right (Compression.maxEarlyTicks 0))
    let prototype = Sim.lowering profile
        lowering = Host.Lowering (C.printTime (seconds 0))
            (C.clock (C.printTime (seconds 0)) (C.tickPosition (fromInteger (C.tickCount firstTick))) rate)
            firstTick (Host.crossingPrecision prototype) (Host.rounding prototype) (Host.compressionChoice prototype) tolerance
    pure (profile,lowering)

data Peer device = Peer !Int32 !(Maybe (C.Tick device)) [Command.Command Motor device] !Bool
    | Halted !(C.Tick device) !Int32
initial :: Peer device
initial = Peer 0 Nothing [] False

-- Commanded pulse count at a fixture timer coordinate, not a mechanical sensor.
positionAt :: C.Tick device -> Peer device -> IO Int32
positionAt _ (Peer origin Nothing _ _) = pure origin
positionAt now (Halted at position) = do
    check "stopped-position observation follows the trigger" (now >= at)
    pure position
positionAt now (Peer origin (Just epoch) reversed _) = do
    pulses <- Firmware.executeFrom epoch (reverse reversed)
    pure (origin + sum [case direction of Steps.Forward -> 1; Steps.Backward -> -1
        | (direction,at) <- pulses, at <= now])

-- Fixture switch threshold derived from the received pulse stream, independently
-- of the host's plan. A threshold after n pulses is not a measured tool position.
pulseAt :: Int -> Peer device -> IO (Maybe (C.Tick device))
pulseAt count (Peer _ (Just epoch) reversed _) | count > 0 = do
    pulses <- Firmware.executeFrom epoch (reverse reversed)
    pure (case drop (count-1) pulses of (_,at):_ -> Just at; [] -> Nothing)
pulseAt _ _ = pure Nothing

-- A trigger discards queued pulses and retains the commanded counter.
halt :: C.Tick device -> Peer device -> IO (Peer device)
halt at peer = do
    position <- positionAt at peer
    pure (Halted at position)

-- Zero position alone cannot distinguish a cancelled queue from future
-- out-and-back motion. The fixture checks the retained command state as well.
requireHalted :: Peer device -> IO ()
requireHalted (Halted _ _) = pure ()
requireHalted _ = fail "trigger did not discard the fixture motor's pending motion"

-- This peer uses fixed fixture schemas and consumes only the bytes received.
-- Its reconstruction has no access to the compiler's chunks or expected ticks.
accept :: Word8 -> B.ByteString -> Peer device -> IO (Peer device,Bool)
accept oid body peer = do
    tags <- right (Command.tags (Command.tag (-32)) (Command.tag 42) (Command.tag 320))
    (command,rest) <- right (Command.decode tags (Command.objectId oid) body)
    check "motion frame contains one complete command for the allocated stepper" (B.null rest)
    -- stepper_stop discards queued moves and sets NEED_RESET; reset_step_clock
    -- clears that flag and places the next timer anchor, retaining position.
    -- A clock reset therefore begins a fresh command trace, not a fresh counter.
    (origin,epoch,commands,lost) <- case peer of
        Peer base anchor pending dropped -> pure (base,anchor,pending,dropped)
        Halted _ position -> case command of
            Command.ResetClock _ -> pure (position,Nothing,[],False)
            _ -> fail "post-stop batch must reset the step clock before supplying motion"
    anchor <- case command of
        Command.ResetClock low -> do
            check "each finite batch resets its idle stepper exactly once" (case epoch of Nothing -> True; _ -> False)
            now <- FixtureClock.sample
            let lifted = C.nearestRepresentative now low
            check "fixture receives its initialization before the declared start" (lifted > now)
            pure (Just lifted)
        _ -> maybe (fail "motion before clock initialization") (pure . Just) epoch
    let dropAck = case command of Command.QueueSteps _ -> not lost; _ -> False
    pure (Peer origin anchor (command:commands) (lost || dropAck),dropAck)

-- A subsequent ordinary uptime query asks the fixture to check the complete
-- received batch. This is a test assertion, not an extra firmware command.
verify :: Peer device -> IO ()
verify (Halted _ _) = pure ()
verify (Peer _ Nothing _ _) = pure ()
verify (Peer _ (Just epoch) reversed lost) = do
    receivedAt <- FixtureClock.sample
    check "peer received the complete preload before its sample-derived start" (receivedAt < epoch)
    pulses <- Firmware.executeFrom epoch (reverse reversed)
    let positions = scanl (\p (direction,_) -> p + case direction of Steps.Forward -> 1; Steps.Backward -> -1) (0 :: Int) pulses
        ticks = map snd pulses
    check "peer reconstructs four 0.2 mm out-and-back motions at 80 steps/mm"
        (length pulses == 128 && minimum positions == 0 && maximum positions == 16 && last positions == 0
            && and (zipWith (<) (epoch:ticks) ticks) && lost)
