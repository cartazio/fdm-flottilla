{-# LANGUAGE RoleAnnotations #-}
-- Provisional composition of monitored motion and retained contact evidence.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Probe
    ( Plan (..), Observation, endstopReadback, contact
    , Outcome (..), EvidenceProblem (..), run ) where

import Data.Bifunctor (first)
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Clock qualified as C
import Fleetholm.Host.Klipper.Contact qualified as Contact
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Host.Klipper.Search qualified as Search
import Fleetholm.Runtime.ClockObservation qualified as ClockObservation
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Klipper.Trigger qualified as Trigger
import Fleetholm.Runtime.Transport.Handle qualified as Port

-- Every channel in the batch attaches to this one trigger group. The batch
-- already identifies the motor set; a second list could only disagree with it.
-- Machine geometry, reference assignment and retract policy are not implicit.
data Plan event sensor device = Plan
    { group :: !(T.Group event device), input :: !(E.Input sensor device)
    , sampling :: !(E.Sampling device), timing :: !(Trigger.Schedule device) }
    deriving (Eq,Show)

type role Observation nominal nominal
data Observation sensor device = Observation !(Query.Sample (Q.EndstopState sensor device))
    !(Contact.Contact sensor device) deriving (Eq,Show)
endstopReadback :: Observation sensor device -> Query.Sample (Q.EndstopState sensor device)
endstopReadback (Observation sample _) = sample
contact :: Observation sensor device -> Contact.Contact sensor device
contact (Observation _ found) = found

data EvidenceProblem device = ClockProblem !(Tracking.Problem device)
    | WindowProblem !C.Problem | ContactProblem !(Contact.Problem device) deriving (Eq,Show)

-- Failure never replaces an owner with a guessed idle connection. In particular,
-- a failed final input query retains the established stop and all motor counters.
-- Finished Nothing means a different stop reason, not successful contact.
data Outcome link event sensor device a
    = Rejected !(Query.StartProblem link) !(Connection.Session link device a)
    | MotionRetained !(Search.Outcome link event sensor device a)
    | ReadbackRejected !(T.Report event device) !(Search.Counters device)
        !(Query.StartProblem link) !(Connection.Session link device a)
    | ReadbackRetained !(T.Report event device) !(Search.Counters device)
        !(Run.Outcome (Query.Session link device a (Q.EndstopState sensor device))
            (Query.Problem link) (Query.Sample (Q.EndstopState sensor device)))
    | EvidenceRejected !(T.Report event device) !(Search.Counters device)
        !(Query.Sample (Q.EndstopState sensor device)) !(EvidenceProblem device)
        !(Connection.Session link device a)
    | Finished !(T.Report event device) !(Search.Counters device)
        !(Maybe (Observation sensor device)) !(Connection.Session link device a)
    deriving (Show)

-- Search's exclusive-object/free-pool/continuing-epoch obligations apply. This
-- operation additionally owns the selected input through readback: no later
-- candidate may replace its nextwake. The single selected input must be the
-- source of ENDSTOP_HIT; sharing the group with another trigger source breaks
-- that correspondence. Notice handlers must preserve these ownership conditions.
--
-- The existing finish deadline covers input readback too. No retry, reference
-- assignment, physical contact timestamp or kinematic reconstruction is inferred.
run :: Search.Options -> Tracking.Tracker device -> Preload.Batch device -> Plan event sensor device
    -> (Connection.Notice link a -> Port.Transport link ()) -> a -> Connection.Session link device a
    -> Port.Transport link (Outcome link event sensor device a)
run options tracked batch plan notify metadata connection = do
    now <- Port.now
    -- Check the final query's schema/ownership before publication changes state.
    case begin now connection of
        Left problem -> pure (Rejected problem connection)
        Right _ -> do
            outcome <- Search.run options tracked batch motion notify metadata connection
            case outcome of
                Search.Finished report counters released
                    | T.triggerReason report == T.endstopHit -> observe report counters released
                    | otherwise -> pure (Finished report counters Nothing released)
                _ -> pure (MotionRetained outcome)
  where
    query = Q.Endstop (input plan)
    begin now = Query.begin query metadata now (Search.finishBy options)
    runner = Run.Options (Search.finishBy options) (Search.replayMode options)
    motion = Trigger.Plan (group plan) (Trigger.OnEndstop (input plan) (sampling plan))
        (fmap (Trigger.motor . S.objectId) (Preload.objects batch)) (timing plan)
    observe report counters released = do
        now <- Port.now
        case begin now released of
            Left problem -> pure (ReadbackRejected report counters problem released)
            Right owner -> do
                outcome <- Run.query runner notify owner
                case outcome of
                    Run.Completed sample finished | Just settled <- Query.release finished ->
                        case interpret report sample of
                            Left problem -> pure (EvidenceRejected report counters sample problem settled)
                            Right found -> pure (Finished report counters (Just (Observation sample found)) settled)
                    _ -> pure (ReadbackRetained report counters outcome)
    interpret report sample = do
        latest <- first ClockProblem (Tracking.predict tracked (Query.receivedAt sample))
        window <- first WindowProblem (C.tickRange (Trigger.startTick (timing plan))
            (C.floorTick (ClockObservation.upper latest)))
        first ContactProblem (Contact.locate window (sampling plan) report (Query.reading sample))
