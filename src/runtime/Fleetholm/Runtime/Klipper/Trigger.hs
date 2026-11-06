{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Exclusive connection adapter for the independently composable protocol.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Trigger
    ( Motor, motor, motorNumber, Schedule, schedule, startTick, initialExpiry, ScheduleProblem (..), Detection (..), Plan (..)
    , Session, Control, run, begin, StartProblem (..), Problem (..), Failure (..)
    , cancel, cancelAt, withdrawn, result, release, failure, nextWake, service, receive, complete ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Maybe (catMaybes,isJust)
import Data.Word (Word8)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Trigger.Protocol (Motor,motor,motorNumber,Schedule,schedule,startTick,initialExpiry,ScheduleProblem (..),Detection (..),Plan (..),Failure (..))
import Fleetholm.Runtime.Klipper.Trigger.Protocol qualified as P
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay

data StartProblem link = NotIdentified | InvalidDeadline | InvalidSetupDeadline | DuplicateObjects ![Word8]
    | Dictionary !D.Problem | Payload !W.FrameProblem | PublicationStart !(Publish.StartProblem link) deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | Publication !(Publish.Problem link)
    | Lifecycle !Failure | Transition !(Publish.StartProblem link) deriving (Eq,Show)
data Phase link event device a = Publishing !(P.Ticket event device) !(Publish.Session link device a)
    | Monitoring !(Connection.Session link device a) | Finished !(Connection.Session link device a) deriving (Eq,Show)
data Session link event sensor device a = Session
    { phase :: !(Phase link event device a), protocol :: !(P.State event sensor device), metadata :: a
    , abandoned :: !(Outbox.Outbox device a), failed :: !(Maybe (Problem link)) } deriving (Eq,Show)

-- This adapter retains exclusive connection ownership. A shared machine service
-- embeds Protocol.State directly and routes its own processed receipts/reports.
begin :: Plan event sensor device -> a -> C.Instant C.Host -> C.Instant C.Host
    -> C.Instant C.Host -> Connection.Session link device a -> Either (StartProblem link) (Session link event sensor device a)
begin specification value now setupBy expires connection = do
    dictionary <- maybe (Left NotIdentified) Right (Connection.dictionary connection)
    (batch,waiting) <- first preparation (P.prepare specification dictionary now setupBy expires)
    publisher <- first PublicationStart (publication now value (P.payloads batch) connection)
    pure (Session (Publishing (P.ticket batch) publisher) waiting value Outbox.empty Nothing)
  where preparation = \case
            P.InvalidDeadline -> InvalidDeadline
            P.InvalidSetupDeadline -> InvalidSetupDeadline
            P.DuplicateObjects objects -> DuplicateObjects objects
            P.Dictionary problem -> Dictionary problem
            P.Payload problem -> Payload problem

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
failure state = case failed state of Just problem -> Just problem; Nothing -> Lifecycle <$> P.failure (protocol state)
withdrawn :: Session link event sensor device a -> Outbox.Outbox device a
withdrawn = abandoned
result :: Session link event sensor device a -> Maybe (T.Report event device)
result state | isJust (failure state) = Nothing
             | Finished connection <- phase state, not (isJust (Connection.failure connection)) = P.result (protocol state)
             | otherwise = Nothing
release :: Session link event sensor device a -> Maybe (Connection.Session link device a)
release state | isJust (result state), Finished connection <- phase state = Just connection
              | otherwise = Nothing
nextWake :: Session link event sensor device a -> Maybe (C.Instant C.Host)
nextWake state | isJust (failure state) || isJust (result state) = Nothing
              | otherwise = case catMaybes [P.nextWake (protocol state),wake] of
                    [] -> Nothing; times -> Just (minimum times)
  where wake = case phase state of
            Publishing _ owner -> Publish.nextWake owner
            Monitoring connection -> Connection.nextWake connection
            Finished _ -> Nothing

withProtocol :: P.Control event sensor device value -> Control link event sensor device a value
withProtocol action = Control $ State.state $ \state ->
    let (value,next) = P.run (protocol state) action in (value,state {protocol=next})
cancel :: T.Reason -> Control link event sensor device a ()
cancel = withProtocol . P.cancel
cancelAt :: C.Instant C.Host -> T.Reason -> Control link event sensor device a ()
cancelAt at = withProtocol . P.cancelAt at
stop :: Problem link -> Control link event sensor device a ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))

transport :: Publish.Control link device a (Either (Publish.Problem link) value)
    -> Connection.Control link device a (Either (Connection.Problem link) value)
    -> Control link event sensor device a (Either (Problem link) value)
transport publishing direct = Control $ State.state $ \state -> case phase state of
    Publishing token owner -> let (value,next) = Publish.run owner publishing
        in (first Publication value,state {phase=Publishing token next})
    Monitoring connection -> let (value,next) = Connection.run connection direct
        in (first Transport value,state {phase=Monitoring next})
    Finished connection -> let (value,next) = Connection.run connection direct
        in (first Transport value,state {phase=Finished next})

-- Apply consumed input/callbacks even after failure. The connection validates
-- monotone time before the protocol enforces its exclusive operation deadline.
settle :: C.Instant C.Host -> Control link event sensor device a (Either (Problem link) value)
    -> Control link event sensor device a (Either (Problem link) value)
settle now action = do
    value <- action
    case value of Left problem -> stop problem; Right _ -> withProtocol (P.advance now) >> pure ()
    stopped <- Control (State.gets failure)
    pure (maybe value Left stopped)

normalize :: C.Instant C.Host -> Control link event sensor device a ()
normalize now = do
    state <- Control State.get
    if isJust (failure state) then pure () else case phase state of
        Publishing token owner
            | P.withdrawRequested (protocol state), not (null (Outbox.pending (Publish.unissued owner))) -> do
                let (unsent,next) = Publish.run owner Publish.withdraw
                Control (State.modify' (\s -> s {phase=Publishing token next,abandoned=unsent}))
                normalize now
            | Just connection <- Publish.release owner -> do
                completed <- withProtocol (P.processed now token)
                case completed of
                    Left _ -> pure ()
                    Right () -> do
                        Control (State.modify' (\s -> s {phase=Monitoring connection}))
                        normalize now
        Monitoring connection
            | isJust (P.result (protocol state)) -> Control (State.modify' (\s -> s {phase=Finished connection}))
            | otherwise -> do
                offered <- withProtocol (P.offer now)
                case offered of
                    Right (Just batch) -> case publication now (metadata state) (P.payloads batch) connection of
                        Left problem -> stop (Transition problem)
                        Right owner -> Control (State.modify' (\s -> s {phase=Publishing (P.ticket batch) owner}))
                    _ -> pure ()
        _ -> pure ()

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
            traverse_ (\case Connection.Unparsed body -> withProtocol (P.observe now body) >> pure (); _ -> pure ()) notices
            normalize now
            stopped <- Control (State.gets failure)
            pure (maybe (Right notices) Left stopped)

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
