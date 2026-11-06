{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RoleAnnotations #-}
-- Trigger lifecycle independent of connection ownership and I/O arbitration.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Trigger.Protocol
    ( Motor, motor, motorNumber, Schedule, schedule, startTick, initialExpiry, ScheduleProblem (..), Detection (..), Plan (..)
    , State, Control, run, prepare, Preparation (..), Failure (..)
    , Batch, payloads, Ticket, ticket, offer, processed, observe, advance, cancel, cancelAt
    , result, failure, nextWake, withdrawRequested ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.List (group,sort)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isJust)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C

type role Motor nominal
newtype Motor device = Motor Word8 deriving (Eq,Show)
motor :: S.ObjectId actuator device -> Motor device
motor = Motor . S.objectIdValue
motorNumber :: Motor device -> Word8
motorNumber (Motor oid) = oid

type role Schedule nominal
data Schedule device = Schedule !(C.Tick device) !Word32 !Word32 deriving (Eq,Show)
data ScheduleProblem = ZeroReportPeriod | ReportNotBeforeExpiry | ExpiryOutsideTimerHorizon deriving (Eq,Show)
-- Unwrapped placement and raw tick periods. Host.Klipper.Trigger admits the
-- initial timers against clock evidence; half-range ordering alone does not.
schedule :: C.Tick device -> Word32 -> Word32 -> Either ScheduleProblem (Schedule device)
schedule at reportTicks leaseTicks
    | reportTicks == 0 = Left ZeroReportPeriod
    | reportTicks >= leaseTicks = Left ReportNotBeforeExpiry
    | leaseTicks >= 2147483648 = Left ExpiryOutsideTimerHorizon
    | otherwise = Right (Schedule at reportTicks leaseTicks)
startTick, initialExpiry :: Schedule device -> C.Tick device
startTick (Schedule at _ _) = at
initialExpiry (Schedule at _ lease) = C.tick (C.tickCount at + toInteger lease)

-- Watchdog expiry and explicit host requests exist independently of a switch.
-- Retraction can retain that protection while moving away from a pressed input.
-- NoEndstop neither samples nor disables an input owned by another operation.
data Detection sensor device = NoEndstop | OnEndstop !(E.Input sensor device) !(E.Sampling device)
    deriving (Eq,Show)
data Plan event sensor device = Plan
    { triggerGroup :: !(T.Group event device), detection :: !(Detection sensor device)
    , motors :: !(NonEmpty (Motor device)), timing :: !(Schedule device)
    } deriving (Eq,Show)
data Preparation = InvalidDeadline | InvalidSetupDeadline | DuplicateObjects ![Word8]
    | Dictionary !D.Problem | Payload !W.FrameProblem deriving (Eq,Show)
data Failure = Expired !(C.Instant C.Host) | SetupExpired !(C.Instant C.Host) | Malformed !T.Problem
    | ConflictingReasons !T.Reason !T.Reason | InactiveBeforeArming !T.Reason
    | Encoding !W.FrameProblem | MissingStopReport | WriteFailed
    | UnexpectedReceipt !Integer deriving (Eq,Show)

-- Tickets belong to one state lineage, not merely to a group object number.
-- The embedding driver must not mix freshly prepared cycles of the same type.
type role Ticket nominal nominal
newtype Ticket event device = Ticket Integer deriving (Eq,Ord,Show)
type role Batch nominal nominal
data Batch event device = Batch !(Ticket event device) ![W.Payload] deriving (Eq,Show)
ticket :: Batch event device -> Ticket event device
ticket (Batch token _) = token
payloads :: Batch event device -> [W.Payload]
payloads (Batch _ bodies) = bodies

data Stage = Starting | Attaching | Arming | Renewing !Word32 | Cleaning deriving (Eq,Show)
data Phase event device = Ready !Stage ![W.Payload] | Waiting !Stage !(Ticket event device)
    | Monitoring | Finished deriving (Eq,Show)
data State event sensor device = State
    { phase :: !(Phase event device), plan :: !(Plan event sensor device), tags :: !(T.Tags device)
    , disable :: ![W.Payload], attachments :: ![W.Payload], arm :: ![W.Payload]
    , setupDeadline :: !(C.Instant C.Host), deadline :: !(C.Instant C.Host), requested :: !(Maybe T.Reason)
    , scheduled :: !(Maybe (C.Instant C.Host,T.Reason))
    , observed :: !(Maybe (T.Report event device)), installed :: !Word32, desired :: !Word32
    , serial :: !Integer, failed :: !(Maybe Failure) } deriving (Eq,Show)

-- The group/motors must be configured and exclusively owned by this operation,
-- with no foreign motor-stop registrations. OnEndstop additionally owns its
-- configured input, with no old sampling. Other operations may
-- use the same connection if they preserve these object and timing contracts.
-- Admit setup before the first movement, and do not reset the attached motors
-- during this activation. Failure retains state; it does not establish cleanup.
-- Arguments after the dictionary are now, setup deadline, activation deadline.
prepare :: Plan event sensor device -> D.Dictionary -> C.Instant C.Host -> C.Instant C.Host
    -> C.Instant C.Host -> Either Preparation (Batch event device,State event sensor device)
prepare specification dictionary now setupBy expires = do
    if expires <= now then Left InvalidDeadline else pure ()
    if setupBy <= now || setupBy > expires then Left InvalidSetupDeadline else pure ()
    let target = triggerGroup specification
        sensors = case detection specification of NoEndstop -> []; OnEndstop sensor _ -> [E.number sensor]
        objects = T.number target : sensors ++ [oid | Motor oid <- NE.toList (motors specification)]
        duplicates = [oid | oid:_:_ <- group (sort objects)]
    if null duplicates then pure () else Left (DuplicateObjects duplicates)
    codec <- first Dictionary (T.resolve dictionary)
    let Schedule firstTick period _ = timing specification
        at = C.lowWord firstTick
        expiry = C.wireValue (C.lowWord (initialExpiry (timing specification)))
        payload = first Payload . W.payload
    start <- payload (T.encode codec target (T.Start at period T.commsTimeout))
    attach <- traverse (\(Motor oid) -> payload (T.encodeStop codec target (S.objectId oid))) (NE.toList (motors specification))
    timeout <- payload (T.encode codec target (T.SetTimeout (C.wireTick expiry)))
    (sampling,stopSampling) <- case detection specification of
        NoEndstop -> pure ([],[])
        OnEndstop sensor samples -> do
            endstop <- first Dictionary (E.resolveSetup dictionary)
            sample <- payload (E.encodeArm endstop sensor at samples target T.endstopHit)
            disabled <- payload (E.encodeDisable endstop sensor)
            pure ([sample],[disabled])
    let initial = Ticket 0
    pure (Batch initial [start],State (Waiting Starting initial) specification codec stopSampling attach (timeout:sampling)
        setupBy expires Nothing Nothing Nothing expiry expiry 1 Nothing)

newtype Control event sensor device value = Control (State.State (State event sensor device) value)
    deriving newtype (Functor,Applicative,Monad)
run :: State event sensor device -> Control event sensor device value -> (value,State event sensor device)
run state (Control action) = State.runState action state
failure :: State event sensor device -> Maybe Failure
failure = failed
result :: State event sensor device -> Maybe (T.Report event device)
result state | not (isJust (failure state)), Finished <- phase state = observed state
             | otherwise = Nothing
nextWake :: State event sensor device -> Maybe (C.Instant C.Host)
nextWake state | isJust (failure state) || isJust (result state) = Nothing
              | otherwise = Just (minimum (deadline state : setup ++ request))
  where
    setup = [setupDeadline state | settingUp (phase state)]
    request = [at | Just (at,_) <- [scheduled state], not (stopping state)]
stopping :: State event sensor device -> Bool
stopping state = isJust (requested state) || isJust (observed state)
settingUp :: Phase event device -> Bool
settingUp (Ready stage _) = setupStage stage
settingUp (Waiting stage _) = setupStage stage
settingUp _ = False
setupStage :: Stage -> Bool
setupStage Starting = True
setupStage Attaching = True
setupStage Arming = True
setupStage _ = False
stop :: Failure -> Control event sensor device ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))
status :: Control event sensor device (Either Failure ())
status = maybe (Right ()) Left <$> Control (State.gets failure)

-- The shared connection remains the monotone host-clock authority. Apply this
-- after it accepts an event time, before interpreting that event's receipts.
advance :: C.Instant C.Host -> Control event sensor device (Either Failure ())
advance now = do
    state <- Control State.get
    if not (isJust (result state)) && now >= deadline state then stop (Expired (deadline state))
    else if settingUp (phase state) && now >= setupDeadline state then stop (SetupExpired (setupDeadline state))
    else case scheduled state of
        Just (at,why) | now >= at, not (isJust (failure state)), not (stopping state) -> cancel why
        _ -> pure ()
    status
cancel :: T.Reason -> Control event sensor device ()
-- Request a firmware effect; neither cancellation nor a processed batch is
-- physical evidence that the mechanism stopped. The MCU retains its first reason.
cancel why = do
    Control (State.modify' (\state -> case requested state of
        Nothing -> state {requested=Just why,scheduled=Nothing}; Just _ -> state))
    normalize

-- Schedule a request, not a failure deadline or a certificate of stopped motion.
-- The earliest request wins; ties retain the first. An immediate request or an
-- observed firmware stop takes precedence over a timer that has not fired yet.
-- Time is validated by the connection before advance can fire the request.
cancelAt :: C.Instant C.Host -> T.Reason -> Control event sensor device ()
cancelAt at why = Control (State.modify' (\state ->
    if stopping state || isJust (failure state) then state else case scheduled state of
        Just (earlier,_) | earlier <= at -> state
        _ -> state {scheduled=Just (at,why)}))

-- An arming batch can lose ONLY its unissued suffix. The driver retains that
-- suffix and drains all issued commands before acknowledging the batch ticket.
-- Attachment batches are never withdrawn: all motors must be attached to stop.
withdrawRequested :: State event sensor device -> Bool
withdrawRequested state = case phase state of
    Waiting Arming _ -> isJust (requested state) || isJust (observed state)
    _ -> False

offer :: C.Instant C.Host -> Control event sensor device (Either Failure (Maybe (Batch event device)))
offer now = do
    _ <- advance now
    normalize
    state <- Control State.get
    case failure state of
        Just problem -> pure (Left problem)
        Nothing -> case phase state of
            Ready stage bodies -> do
                let token = Ticket (serial state)
                Control (State.modify' (\s -> s {phase=Waiting stage token,serial=serial s+1}))
                pure (Right (Just (Batch token bodies)))
            _ -> pure (Right Nothing)

-- Evidence obligation: the ticket's issued commands have all finished firmware
-- dispatch; any unissued suffix was withdrawn and retained by the driver. Other
-- clients' receipts and data-response ACKs cannot discharge this obligation.
processed :: C.Instant C.Host -> Ticket event device -> Control event sensor device (Either Failure ())
processed now token@(Ticket value) = do
    _ <- advance now
    state <- Control State.get
    if isJust (failure state) then status else do
        case phase state of
            Waiting stage expected | token == expected -> case stage of
                Starting -> ready Attaching (attachments state)
                Attaching | isJust (requested state) -> cleanup
                          | otherwise -> ready Arming (arm state)
                Arming -> Control (State.modify' (\s -> s {phase=Monitoring}))
                Renewing at -> Control (State.modify' (\s -> s {phase=Monitoring,installed=at}))
                Cleaning | isJust (observed state) -> Control (State.modify' (\s -> s {phase=Finished}))
                         | otherwise -> stop MissingStopReport
            _ -> stop (UnexpectedReceipt value)
        normalize
        status

ready :: Stage -> [W.Payload] -> Control event sensor device ()
ready stage bodies = Control (State.modify' (\s -> s {phase=Ready stage bodies}))
cleanup :: Control event sensor device ()
cleanup = do
    state <- Control State.get
    let why = maybe T.hostRequest id (requested state)
    case W.payload (T.encode (tags state) (triggerGroup (plan state)) (T.Fire why)) of
        Left problem -> stop (Encoding problem)
        Right body -> ready Cleaning (disable state ++ [body])
normalize :: Control event sensor device ()
normalize = do
    state <- Control State.get
    if isJust (failure state) then pure () else case phase state of
        Ready Arming _ | stopping state -> cleanup
        Monitoring | stopping state -> cleanup
                   | desired state /= installed state -> case W.payload
                       (T.encode (tags state) (triggerGroup (plan state)) (T.SetTimeout (C.wireTick (desired state)))) of
                        Left problem -> stop (Encoding problem)
                        Right body -> ready (Renewing (desired state)) [body]
        _ -> pure ()

observe :: C.Instant C.Host -> ByteString -> Control event sensor device (Either Failure ())
observe now body = do
    _ <- advance now
    state <- Control State.get
    if isJust (failure state) || starting (phase state) then status else do
        case T.decodeReport (tags state) (triggerGroup (plan state)) body of
            Left (T.UnexpectedResponse _) -> pure ()
            Left (T.UnexpectedObject _ _) -> pure ()
            Left problem -> stop (Malformed problem)
            Right report | not (T.canTrigger report) ->
                if attaching (phase state) then stop (InactiveBeforeArming (T.triggerReason report))
                else case observed state of
                    Just previous | T.triggerReason previous /= T.triggerReason report ->
                        stop (ConflictingReasons (T.triggerReason previous) (T.triggerReason report))
                    _ -> Control (State.modify' (\s -> s {observed=Just report}))
            Right report -> do
                let Schedule _ _ lease = timing (plan state)
                    candidate = C.wireValue (T.reportedClock report) + lease
                    distance = candidate - desired state
                if distance > 0 && distance < 2147483648
                    then Control (State.modify' (\s -> s {desired=candidate})) else pure ()
        normalize
        status
  where
    starting (Ready Starting _) = True
    starting (Waiting Starting _) = True
    starting _ = False
    attaching (Ready Attaching _) = True
    attaching (Waiting Attaching _) = True
    attaching _ = False
