{-# LANGUAGE RoleAnnotations #-}
-- Provisional finite, single-MCU monitored motion. No reference-setting policy.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Search
    ( Options (..), Problem (..), admit, PreparationProblem (..), Outcome (..), run
    , Counters, counter, Counter, Position ) where

import Data.Bifunctor (first)
import Data.Int (Int32)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Word (Word8)
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Clock qualified as C
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Host.Klipper.Trigger qualified as HostTrigger
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Klipper.Trigger qualified as Trigger
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Transport.Handle qualified as Port

-- Both publication and trigger setup must finish within the shared setup budget.
-- finishBy includes cleanup and sequential counter queries, not just motion.
data Options = Options
    { setupBy :: !(C.Instant C.Host), finishBy :: !(C.Instant C.Host), replayMode :: !Replay.Mode }
    deriving (Eq,Show)
data Problem device = MotionTiming !(Preload.TimingProblem device)
    | TriggerTiming !(HostTrigger.TimingProblem device)
    | MotorMismatch ![Word8] ![Word8]
    | MonitoringAfterMotion !(C.Tick device) !(C.Tick device)
    | NoCleanupBudget !(C.Instant C.Host) !(C.Instant C.Host)
    deriving (Eq,Show)

-- Accumulate independent cross-stage errors before the first transmitted byte.
-- Equality of sorted lists also rejects duplicate attachments. Stationary
-- channels count: their reset commands still touch the firmware motor objects.
admit :: C.Instant C.Host -> Options -> Tracking.Tracker device -> Preload.Batch device
    -> Trigger.Plan event sensor device -> Either (NonEmpty (Problem device)) ()
admit now options tracked batch plan = case faults of
    [] -> Right (); problem:rest -> Left (problem :| rest)
  where
    moving = sort (NE.toList (Preload.objects batch))
    attached = sort (map Trigger.motorNumber (NE.toList (Trigger.motors plan)))
    monitor = Trigger.startTick (Trigger.timing plan)
    start = Preload.earliestStart batch
    cutoff = Tracking.pastTick tracked (Preload.endTick batch)
    collect wrap = either (map wrap . NE.toList) (const [])
    faults = collect MotionTiming (Preload.admit now (setupBy options) tracked batch)
        ++ collect TriggerTiming (HostTrigger.admit now (setupBy options) tracked (Trigger.timing plan))
        ++ [MotorMismatch moving attached | moving /= attached]
        ++ [MonitoringAfterMotion monitor start | monitor > start]
        ++ [NoCleanupBudget cutoff (finishBy options) | cutoff >= finishBy options]

-- The actuator type was existentially erased when channels entered the batch.
-- Keep that erasure explicit here; these are signed firmware counters, not
-- physical positions, unwrapped step indices or contact coordinates.
data Counter
type Position device = Codec.Position Counter device
type role Counters nominal
newtype Counters device = Counters [(Word8,Query.Sample Int32)] deriving (Eq,Show)
counter :: S.ObjectId actuator device -> Counters device -> Maybe (Query.Sample Int32)
counter object (Counters samples) = lookup (S.objectIdValue object) samples
positionQuery :: Word8 -> Codec.Query device (Position device)
positionQuery = Codec.StepperPosition . S.objectId

data PreparationProblem link device
    = Admission !(NonEmpty (Problem device))
    | TriggerPreparation !(HostTrigger.StartProblem link device)
    | ReadbackPreparation !Word8 !(Query.StartProblem link)
    | PublicationPreparation !(Preload.StartProblem link device)
    deriving (Eq,Show)

-- Each alternative retains the actual owner; none implies rollback. In
-- particular, activation rejection after publication leaves queued motion.
-- Rejected alone means this operation has submitted nothing.
-- Retained Completed outcomes represent a violated runner/release invariant
-- and are deliberately preserved rather than replaced by a fabricated session.
data Outcome link event sensor device a
    = Rejected !(PreparationProblem link device) !(Connection.Session link device a)
    | PublicationRetained !(Run.Outcome (Publish.Session link device a) (Publish.Problem link) ())
    | ActivationRejected !(HostTrigger.StartProblem link device) !(Connection.Session link device a)
    | TriggerRetained !(Run.Outcome (Trigger.Session link event sensor device a) (Trigger.Problem link) (T.Report event device))
    | ReadbackRejected !(T.Report event device) !(Counters device) !Word8
        !(Query.StartProblem link) !(Connection.Session link device a)
    | ReadbackRetained !(T.Report event device) !(Counters device) !Word8
        !(Run.Outcome (Query.Session link device a (Position device)) (Query.Problem link) (Query.Sample (Position device)))
    | Finished !(T.Report event device) !(Counters device) !(Connection.Session link device a)
    deriving (Show)

-- Exclusive configured/idle motors, an exclusive free move pool and a continuing
-- MCU epoch remain caller obligations. Preflight checks schemas and timing but
-- does not guarantee I/O latency. The scheduled PAST_END_TIME is a request;
-- firmware's first stop reason wins. Readbacks occur only after settled cleanup.
-- No automatic retry, motor enable, reference assignment or physical accuracy
-- claim is hidden in this operation. Multi-MCU coordination is a separate task.
run :: Options -> Tracking.Tracker device -> Preload.Batch device -> Trigger.Plan event sensor device
    -> (Connection.Notice link a -> Port.Transport link ()) -> a -> Connection.Session link device a
    -> Port.Transport link (Outcome link event sensor device a)
run options tracked batch plan notify metadata connection = do
    now <- Port.now
    case admit now options tracked batch plan of
        Left problems -> pure (Rejected (Admission problems) connection)
        Right () -> case activation now connection of
            Left problem -> pure (Rejected (TriggerPreparation problem) connection)
            Right _ -> case traverse (\oid -> first (oid,) (Query.begin (positionQuery oid)
                    metadata now (finishBy options) connection)) objects of
                Left (oid,problem) -> pure (Rejected (ReadbackPreparation oid problem) connection)
                Right _ -> publish
  where
    objects = NE.toList (Preload.objects batch)
    empty = Counters []
    activation now = HostTrigger.begin plan metadata now (setupBy options) (finishBy options) tracked
    runner = Run.Options (finishBy options) (replayMode options)
    publish = do
        started <- Preload.publish (setupBy options) (replayMode options) tracked notify metadata batch connection
        case started of
            Left problem -> pure (Rejected (PublicationPreparation problem) connection)
            Right outcome -> case outcome of
                Run.Completed () owner | Just released <- Publish.release owner -> monitor released
                _ -> pure (PublicationRetained outcome)
    monitor released = do
        now <- Port.now
        case activation now released of
            Left problem -> pure (ActivationRejected problem released)
            Right owner -> do
                let cutoff = Tracking.pastTick tracked (Preload.endTick batch)
                    ((),scheduled) = Trigger.run owner (Trigger.cancelAt cutoff T.pastEndTime)
                outcome <- Run.trigger runner notify scheduled
                case outcome of
                    Run.Completed report stopped | Just settled <- Trigger.release stopped -> readback report empty objects settled
                    _ -> pure (TriggerRetained outcome)
    readback report samples [] settled = pure (Finished report samples settled)
    readback report samples@(Counters collected) (oid:rest) settled = do
        now <- Port.now
        case Query.begin (positionQuery oid) metadata now (finishBy options) settled of
            Left problem -> pure (ReadbackRejected report samples oid problem settled)
            Right owner -> do
                outcome <- Run.query runner notify owner
                case outcome of
                    Run.Completed sample finished | Just released <- Query.release finished ->
                        readback report (Counters ((oid,fmap Codec.positionCount sample):collected)) rest released
                    _ -> pure (ReadbackRetained report samples oid outcome)
