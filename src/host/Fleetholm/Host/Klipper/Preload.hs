{-# LANGUAGE RoleAnnotations #-}
-- Finite compiled motion through the established Klipper connection.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Preload
    ( Channel, channel, Batch, assemble, Problem (..), frames, moveCount, earliestStart, endTick, objects
    , startAfter, admit, TimingProblem (..), StartProblem (..), publish ) where

import Data.Bifunctor (first)
import Data.Either (lefts,rights)
import Data.List (group,sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Word (Word8,Word16)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic (Located)
import Fleetholm.Host qualified as Host
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Runtime.ClockObservation qualified as Observation
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Transport.Handle qualified as Port

data Problem = DuplicateObject !Word8 | InsufficientMoves !Int !Word16
    | SourceBarrier !Word8 !(Located (C.Instant C.Print)) | Payload !Word8 !W.FrameProblem
    deriving (Eq,Show)

-- Bind each actuator before erasing its coordinate/source types. A batch can
-- then contain linear and rotary channels without conflating their units.
type role Channel nominal
data Channel device = Channel
    { channelObject :: !Word8, channelAnchor :: !(C.Tick device), channelEnd :: !(C.Tick device)
    , channelFirstStep :: !(Maybe (C.Tick device)), channelMoves :: !Int
    , channelPayloads :: [Either Problem W.Payload] } deriving (Eq,Show)

channel :: Image.Binding actuator device -> Host.Output dimension source actuator device -> Channel device
channel binding output = Channel object (Host.anchorTick output) (Host.endTick output) firstStep (length runs)
    (map encode (Host.instructions output))
  where
    object = Command.objectIdValue (Image.objectId binding)
    runs = [chunk | Host.Run chunk <- Host.events output]
    firstStep = case runs of
        [] -> Nothing
        chunk:_ -> Just (C.tick (C.tickCount (Compression.anchor chunk)
            + Compression.intervalTicks (Compression.command chunk)))
    encode (Host.WaitUntil marker) = Left (SourceBarrier object marker)
    encode (Host.Device command) = first (Payload object) (W.payload (Image.encode binding command))

type role Batch nominal
data Batch device = Batch
    { batchStart :: !(C.Tick device), batchEnd :: !(C.Tick device), batchMoves :: !Int
    , batchObjects :: !(NonEmpty Word8)
    , batchFirstSteps :: ![(Word8,C.Tick device)], batchPayloads :: ![W.Payload] } deriving (Eq,Show)
objects :: Batch device -> NonEmpty Word8
objects = batchObjects
frames :: Batch device -> [W.Payload]
frames = batchPayloads
moveCount :: Batch device -> Int
moveCount = batchMoves
earliestStart :: Batch device -> C.Tick device
earliestStart = batchStart
-- Inclusive bound across every channel, including channels without pulses.
-- Tracking.pastTick can predict clock passage beyond it; execution and stopped
-- counter reconciliation still require their own observations.
endTick :: Batch device -> C.Tick device
endTick = batchEnd

-- The caller supplies CURRENT free move slots shared by these idle steppers,
-- not the device's nominal total. No concurrent producer may spend them.
-- Counting every run is conservative: it takes no credit for firmware freeing
-- a move on activation. Other producers' reservations remain the caller's duty.
-- Concatenation preserves each stream's order; all dispatch must precede start.
assemble :: Word16 -> NonEmpty (Channel device) -> Either (NonEmpty Problem) (Batch device)
assemble available channels = case faults of
    problem:rest -> Left (problem :| rest)
    [] -> Right (Batch (minimum (channelAnchor <$> channels)) (maximum (channelEnd <$> channels))
        needed (channelObject <$> channels) firstSteps (rights encoded))
  where
    inputs = NE.toList channels
    needed = sum (map channelMoves inputs)
    firstSteps = [(channelObject input,at) | input <- inputs, Just at <- [channelFirstStep input]]
    encoded = concatMap channelPayloads inputs
    repeated = [object | object:_:_ <- group (sort (map channelObject inputs))]
    faults = map DuplicateObject repeated ++ [InsufficientMoves needed available | needed > fromIntegral available]
        ++ lefts encoded

data TimingProblem device = DeadlineNotFuture !(C.Instant C.Host) !(C.Instant C.Host)
    | Clock !(Tracking.Problem device)
    | StartNotAfterDeadline !(C.Tick device) !(Observation.Bounds device)
    | TimerHorizon !Word8 !(C.Tick device) !(Observation.Bounds device)
    deriving (Eq,Show)
data StartProblem link device = Timing !(NonEmpty (TimingProblem device))
    | Publication !(Publish.StartProblem link) deriving (Eq,Show)

-- Integer successor, including when the reachable upper endpoint is integral.
-- This places an anchor; it does not calibrate the trajectory's duration.
startAfter :: Tracking.Tracker device -> C.Instant C.Host -> Either (Tracking.Problem device) (C.Tick device)
startAfter tracked deadline = do
    reachable <- Tracking.predict tracked deadline
    pure (C.tick (C.tickCount (C.floorTick (Observation.upper reachable)) + 1))

-- Assumes one continuing MCU epoch and the tracker's supplied rate bounds.
-- The first activation of each idle stepper is scheduled from the command
-- handler. Its low-word time must remain inside the signed timer horizon even
-- at the earliest possible dispatch. Later activations use validated intervals.
-- The firmware reads a floor counter, including at fractional clock bounds.
admit :: C.Instant C.Host -> C.Instant C.Host -> Tracking.Tracker device -> Batch device
    -> Either (NonEmpty (TimingProblem device)) ()
admit now deadline tracked batch
    | deadline <= now = Left (DeadlineNotFuture now deadline :| [])
    | otherwise = do
        current <- first ((:| []) . Clock) (Tracking.predict tracked now)
        latest <- first ((:| []) . Clock) (Tracking.predict tracked deadline)
        let start = earliestStart batch
            faults = [StartNotAfterDeadline start latest
                     | fromInteger (C.tickCount start) <= C.tickCoordinate (Observation.upper latest)]
                ++ [TimerHorizon object at current | (object,at) <- batchFirstSteps batch,
                    C.tickCount at - C.tickCount (C.floorTick (Observation.lower current)) >= 2147483648]
        case faults of [] -> Right (); problem:rest -> Left (problem :| rest)

-- The steppers must be configured, idle, enabled appropriately and referenced
-- as required by the admitted motion. Binding/clock/device identity and exclusive
-- move-pool ownership are caller contracts. A failed preload can have partial
-- physical effects; the returned publication owner retains issued/unissued work.
-- Success is dispatch before start, not completed or accurate physical motion.
publish :: C.Instant C.Host -> Replay.Mode -> Tracking.Tracker device
    -> (Connection.Notice link a -> Port.Transport link ()) -> a -> Batch device
    -> Connection.Session link device a
    -> Port.Transport link (Either (StartProblem link device)
        (Run.Outcome (Publish.Session link device a) (Publish.Problem link) ()))
publish deadline replay tracked notify metadata batch connection = do
    now <- Port.now
    let queue = foldl' (\outbox body -> Outbox.enqueue body [] metadata outbox) Outbox.empty (frames batch)
        started = do
            first Timing (admit now deadline tracked batch)
            first Publication (Publish.begin Publish.Processed now queue connection)
    case started of
        Left problem -> pure (Left problem)
        Right owner -> Right <$> Run.publish (Run.Options deadline replay) notify owner
