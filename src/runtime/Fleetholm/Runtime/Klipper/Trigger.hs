{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RoleAnnotations #-}
-- One trigger activation on one exclusively owned MCU connection.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Trigger
    ( Motor, motor, Schedule, schedule, ScheduleProblem (..), Plan (..)
    , Session, Control, run, begin, StartProblem (..), Problem (..), Failure (..)
    , cancel, withdrawn, result, release, failure, nextWake, service, receive, complete ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.List (group,sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes,isJust)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay

-- Erase actuator type only after retaining the device identity of its binding.
type role Motor nominal
newtype Motor device = Motor Word8 deriving (Eq,Show)
motor :: S.ObjectId actuator device -> Motor device
motor = Motor . S.objectIdValue

type role Schedule nominal
data Schedule device = Schedule !(C.WireTick device) !Word32 !Word32 deriving (Eq,Show)
data ScheduleProblem = ZeroReportPeriod | ReportNotBeforeExpiry | ExpiryOutsideTimerHorizon deriving (Eq,Show)
-- Periods are device ticks. The caller admits the absolute first sampling/
-- reporting time against its clock model and setup latency. Renewal derives
-- from MCU reports, never from host reception time. Half-range ordering follows
-- the firmware's signed timer comparisons; this does not establish an epoch.
schedule :: C.WireTick device -> Word32 -> Word32 -> Either ScheduleProblem (Schedule device)
schedule firstSample reportTicks leaseTicks
    | reportTicks == 0 = Left ZeroReportPeriod
    | reportTicks >= leaseTicks = Left ReportNotBeforeExpiry
    | leaseTicks >= 2147483648 = Left ExpiryOutsideTimerHorizon
    | otherwise = Right (Schedule firstSample reportTicks leaseTicks)

data Plan event sensor device = Plan
    { triggerGroup :: !(T.Group event device), input :: !(E.Input sensor device)
    , motors :: !(NonEmpty (Motor device)), samples :: !(E.Sampling device), timing :: !(Schedule device)
    } deriving (Eq,Show)
data StartProblem link = NotIdentified | InvalidDeadline | DuplicateObjects ![Word8]
    | Dictionary !D.Problem | Payload !W.FrameProblem | PublicationStart !(Publish.StartProblem link) deriving (Eq,Show)
data Failure = Expired !(C.Instant C.Host) | Malformed !T.Problem
    | ConflictingReasons !T.Reason !T.Reason | InactiveBeforeArming !T.Reason
    | Encoding !W.FrameProblem | MissingStopReport | WriteFailed deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | Publication !(Publish.Problem link)
    | Lifecycle !Failure | Transition !(Publish.StartProblem link) deriving (Eq,Show)

data Stage = Starting | Attaching | Arming | Renewing !Word32 | Cleaning deriving (Eq,Show)
data Phase link device a = Publishing !Stage !(Publish.Session link device a)
    | Monitoring !(Connection.Session link device a) | Finished !(Connection.Session link device a) deriving (Eq,Show)
data Session link event sensor device a = Session
    { phase :: !(Phase link device a), plan :: !(Plan event sensor device)
    , tags :: !(T.Tags device), disable :: !W.Payload, attachments :: ![W.Payload], arm :: ![W.Payload]
    , metadata :: a, deadline :: !(C.Instant C.Host), requested :: !(Maybe T.Reason)
    , observed :: !(Maybe (T.Report event device)), installed :: !Word32, desired :: !Word32
    , abandoned :: !(Outbox.Outbox device a)
    , failed :: !(Maybe (Problem link)) } deriving (Eq,Show)

-- Preconditions: configured objects, no other producer, no earlier sampling
-- timer for this input and no motor stop registrations owned by another group.
-- The motion producer must have admitted setup before its first movement and
-- must not reset these motors during this activation. A failed owner retains
-- its state; neither a deadline nor transport failure is successful cleanup.
begin :: Plan event sensor device -> a -> C.Instant C.Host -> C.Instant C.Host
    -> Connection.Session link device a -> Either (StartProblem link) (Session link event sensor device a)
begin specification value now expires connection = do
    if expires <= now then Left InvalidDeadline else pure ()
    let target = triggerGroup specification
        sensor = input specification
        objects = T.number target : E.number sensor : [oid | Motor oid <- NE.toList (motors specification)]
        duplicates = [oid | oid:_:_ <- group (sort objects)]
    if null duplicates then pure () else Left (DuplicateObjects duplicates)
    dictionary <- maybe (Left NotIdentified) Right (Connection.dictionary connection)
    codec <- first Dictionary (T.resolve dictionary)
    endstop <- first Dictionary (E.resolveSetup dictionary)
    let Schedule at reportTicks leaseTicks = timing specification
        expiry = C.wireValue at + leaseTicks
        payload = first Payload . W.payload
    start <- payload (T.encode codec target (T.Start at reportTicks T.commsTimeout))
    attach <- traverse (\(Motor oid) -> payload (T.encodeStop codec target (S.objectId oid))) (NE.toList (motors specification))
    expiryCommand <- payload (T.encode codec target (T.SetTimeout (C.wireTick expiry)))
    sampleCommand <- payload (E.encodeArm endstop sensor at (samples specification) target T.endstopHit)
    stopSampling <- payload (E.encodeDisable endstop sensor)
    publisher <- first PublicationStart (publication now value [start] connection)
    pure (Session (Publishing Starting publisher) specification codec stopSampling attach [expiryCommand,sampleCommand]
        value expires Nothing Nothing expiry expiry Outbox.empty Nothing)

publication :: C.Instant C.Host -> a -> [W.Payload] -> Connection.Session link device a
    -> Either (Publish.StartProblem link) (Publish.Session link device a)
publication now value bodies = Publish.begin Publish.Processed now
    (foldl' (\queue body -> Outbox.enqueue body [] value queue) Outbox.empty bodies)

newtype Control link event sensor device a value = Control (State.State (Session link event sensor device a) value)
    deriving newtype (Functor,Applicative,Monad)
run :: Session link event sensor device a -> Control link event sensor device a value
    -> (value,Session link event sensor device a)
run state (Control action) = State.runState action state
failure :: Session link event sensor device a -> Maybe (Problem link)
failure = failed
withdrawn :: Session link event sensor device a -> Outbox.Outbox device a
withdrawn = abandoned
result :: Session link event sensor device a -> Maybe (T.Report event device)
result state | isJust (failure state) = Nothing
             | Finished connection <- phase state, not (isJust (Connection.failure connection)) = observed state
             | otherwise = Nothing
release :: Session link event sensor device a -> Maybe (Connection.Session link device a)
release state | isJust (result state), Finished connection <- phase state = Just connection
              | otherwise = Nothing
nextWake :: Session link event sensor device a -> Maybe (C.Instant C.Host)
nextWake state | isJust (failure state) || isJust (result state) = Nothing
              | otherwise = Just (minimum (deadline state : catMaybes [wake]))
  where wake = case phase state of
            Publishing _ owner -> Publish.nextWake owner
            Monitoring connection -> Connection.nextWake connection
            Finished _ -> Nothing

-- Cancellation requests a firmware effect. It does not discard already issued
-- work, overwrite the MCU's first reason, or claim that the motors have stopped.
cancel :: T.Reason -> Control link event sensor device a ()
cancel why = Control (State.modify' (\state -> case requested state of
    Nothing -> state {requested=Just why}; Just _ -> state))
stop :: Problem link -> Control link event sensor device a ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))

-- Exactly one existing owner contains the connection at every stage. The
-- publication owner retains replay, credit, unsent commands and write callbacks.
transport :: Publish.Control link device a (Either (Publish.Problem link) value)
    -> Connection.Control link device a (Either (Connection.Problem link) value)
    -> Control link event sensor device a (Either (Problem link) value)
transport publishing direct = Control $ State.state $ \state -> case phase state of
    Publishing stage owner -> let (value,next) = Publish.run owner publishing
        in (first Publication value,state {phase=Publishing stage next})
    Monitoring connection -> let (value,next) = Connection.run connection direct
        in (first Transport value,state {phase=Monitoring next})
    Finished connection -> let (value,next) = Connection.run connection direct
        in (first Transport value,state {phase=Finished next})

settle :: C.Instant C.Host -> Control link event sensor device a (Either (Problem link) value)
    -> Control link event sensor device a (Either (Problem link) value)
settle now action = do
    before <- Control State.get
    value <- action
    case value of
        Left problem -> stop problem
        Right _ | not (isJust (result before)) && now >= deadline before -> stop (Lifecycle (Expired (deadline before)))
        _ -> pure ()
    stopped <- Control (State.gets failure)
    pure (maybe value Left stopped)

startStage :: C.Instant C.Host -> Stage -> [W.Payload] -> Connection.Session link device a
    -> Control link event sensor device a ()
startStage now stage bodies connection = do
    state <- Control State.get
    case publication now (metadata state) bodies connection of
        Left problem -> stop (Transition problem)
        Right owner -> Control (State.modify' (\s -> s {phase=Publishing stage owner}))

cleanup :: C.Instant C.Host -> Connection.Session link device a -> Control link event sensor device a ()
cleanup now connection = do
    state <- Control State.get
    let why = maybe T.hostRequest id (requested state)
    case W.payload (T.encode (tags state) (triggerGroup (plan state)) (T.Fire why)) of
        Left problem -> stop (Lifecycle (Encoding problem))
        Right body -> startStage now Cleaning [disable state,body] connection

normalize :: C.Instant C.Host -> Control link event sensor device a ()
normalize now = do
    state <- Control State.get
    if isJust (failure state) then pure () else case phase state of
        Publishing Arming owner
            | isJust (requested state) || isJust (observed state)
            , not (null (Outbox.pending (Publish.unissued owner))) -> do
                let (unsent,next) = Publish.run owner Publish.withdraw
                Control (State.modify' (\s -> s {phase=Publishing Arming next,abandoned=unsent}))
                normalize now
        Publishing stage owner | Just connection <- Publish.release owner -> case stage of
            Starting -> startStage now Attaching (attachments state) connection
            Attaching | isJust (requested state) -> cleanup now connection
                      | otherwise -> startStage now Arming (arm state) connection
            Arming -> monitor connection
            Renewing at -> Control (State.modify' (\s -> s {installed=at})) >> monitor connection
            Cleaning | isJust (observed state) -> Control (State.modify' (\s -> s {phase=Finished connection}))
                     | otherwise -> stop (Lifecycle MissingStopReport)
        Monitoring connection
            | isJust (requested state) || isJust (observed state) -> cleanup now connection
            | desired state /= installed state -> case W.payload
                (T.encode (tags state) (triggerGroup (plan state)) (T.SetTimeout (C.wireTick (desired state)))) of
                    Left problem -> stop (Lifecycle (Encoding problem))
                    Right body -> startStage now (Renewing (desired state)) [body] connection
        _ -> pure ()
  where monitor connection = do
            Control (State.modify' (\s -> s {phase=Monitoring connection}))
            normalize now

service :: C.Instant C.Host -> Replay.Mode
    -> Control link event sensor device a (Either (Problem link) (Link.Decision link))
service now mode = do
    advanced <- settle now (transport (Publish.advance now) (Connection.advance now))
    case advanced of
        Left problem -> pure (Left problem)
        Right () -> do
            normalize now
            state <- Control State.get
            case failure state of
                Just problem -> pure (Left problem)
                Nothing | isJust (result state) -> pure (Right Link.NoOutput)
                        | otherwise -> settle now (transport (Publish.service now mode) (Connection.service now mode))

receive :: C.Instant C.Host -> ByteString
    -> Control link event sensor device a (Either (Problem link) [Connection.Notice link a])
receive now bytes = do
    received <- settle now (transport (Publish.receive now bytes) (Connection.receive now bytes))
    case received of
        Left problem -> pure (Left problem)
        Right notices -> do
            traverse_ observe notices
            normalize now
            stopped <- Control (State.gets failure)
            pure (maybe (Right notices) Left stopped)
  where
    observe (Connection.Unparsed body) = do
        state <- Control State.get
        case phase state of
            Publishing Starting _ -> pure () -- discard earlier-cycle reports before the start fence
            _ | isJust (failure state) -> pure ()
              | otherwise -> case T.decodeReport (tags state) (triggerGroup (plan state)) body of
                Left (T.UnexpectedResponse _) -> pure ()
                Left (T.UnexpectedObject _ _) -> pure ()
                Left problem -> stop (Lifecycle (Malformed problem))
                Right report | not (T.canTrigger report) -> case phase state of
                    Publishing Attaching _ -> stop (Lifecycle (InactiveBeforeArming (T.triggerReason report)))
                    _ -> case observed state of
                        Just previous | T.triggerReason previous /= T.triggerReason report ->
                            stop (Lifecycle (ConflictingReasons (T.triggerReason previous) (T.triggerReason report)))
                        _ -> Control (State.modify' (\s -> s {observed=Just report}))
                Right report -> do
                    let Schedule _ _ leaseTicks = timing (plan state)
                        candidate = C.wireValue (T.reportedClock report) + leaseTicks
                        distance = candidate - desired state
                    if distance > 0 && distance < 2147483648
                        then Control (State.modify' (\s -> s {desired=candidate})) else pure ()
    observe _ = pure ()

complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion
    -> Control link event sensor device a (Either (Problem link) ())
complete now token outcome = do
    completed <- settle now (transport (Publish.complete now token outcome) (Connection.complete now token outcome))
    case completed of
        Left problem -> pure (Left problem)
        Right () -> do
            if outcome == Link.Failed then stop (Lifecycle WriteFailed) else normalize now
            stopped <- Control (State.gets failure)
            pure (maybe (Right ()) Left stopped)
