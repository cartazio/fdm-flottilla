{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- One typed observation query on an exclusively owned, established connection.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Query
    ( Session, Control, run, begin, StartProblem (..), Problem (..), Failure (..)
    , Sample, issuedAt, receivedAt, reading, result, failure, release
    , nextWake, service, receive, complete ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Foldable (traverse_)
import Data.Maybe (catMaybes, isJust)
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

data Sample value = Sample !(C.Instant C.Host) !(C.Instant C.Host) value deriving (Eq,Show,Functor)
issuedAt, receivedAt :: Sample value -> C.Instant C.Host
issuedAt (Sample at _ _) = at
receivedAt (Sample _ at _) = at
reading :: Sample value -> value
reading (Sample _ _ value) = value

data Failure = Expired !(C.Instant C.Host) | Malformed !Codec.Problem | WriteFailed deriving (Eq,Show)
data StartProblem link = NotIdentified | InvalidDeadline | OutstandingCommands !Int | OutstandingWrite
    | Dictionary !D.Problem | Payload !W.FrameProblem | StartTransport !(Connection.Problem link) deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | Exchange !Failure deriving (Eq,Show)
data Phase value = Queued | AwaitAck !(C.Instant C.Host) | AwaitReply !(C.Instant C.Host)
    | Answered !(Sample value) deriving (Eq,Show)
data Session link device a value = Session
    { connection :: !(Connection.Session link device a), tags :: !(Codec.Tags device value)
    , payload :: !W.Payload, metadata :: a, phase :: !(Phase value)
    , deadline :: !(C.Instant C.Host), failed :: !(Maybe Failure) } deriving (Eq,Show)

-- No earlier query of this response kind and selected object may remain
-- outstanding, and the ordered transport must belong to one continuing MCU epoch. The reply carries
-- no request ID. Under those preconditions the first issue time and delivered
-- response time bracket firmware sampling. Replay keeps the first issue time;
-- OS submission/completion time is neither the sampling instant nor a midpoint.
-- No fresh query retry, clock fit, drift assumption or epoch lifting is hidden.
begin :: Codec.Query device value -> a -> C.Instant C.Host -> C.Instant C.Host
    -> Connection.Session link device a -> Either (StartProblem link) (Session link device a value)
begin query value now expires transport = do
    if expires <= now then Left InvalidDeadline else pure ()
    dictionary <- maybe (Left NotIdentified) Right (Connection.dictionary transport)
    if Connection.inFlight transport /= 0 then Left (OutstandingCommands (Connection.inFlight transport)) else pure ()
    if Connection.writePending transport then Left OutstandingWrite else pure ()
    schemas <- first Dictionary (Codec.resolve query dictionary)
    body <- first Payload (W.payload (Codec.encodeRequest schemas))
    let (advanced,observed) = Connection.run transport (Connection.advance now)
    first StartTransport advanced
    pure (Session observed schemas body value Queued expires Nothing)

newtype Control link device a value result = Control (State.State (Session link device a value) result)
    deriving newtype (Functor,Applicative,Monad)
run :: Session link device a value -> Control link device a value result -> (result,Session link device a value)
run state (Control action) = State.runState action state
failure :: Session link device a value -> Maybe Failure
failure = failed
result :: Session link device a value -> Maybe (Sample value)
result state
    | isJust (failure state) || isJust (Connection.failure (connection state))
        || Connection.inFlight (connection state) /= 0 || Connection.writePending (connection state) = Nothing
    | Answered sample <- phase state = Just sample
    | otherwise = Nothing
release :: Session link device a value -> Maybe (Connection.Session link device a)
release state = connection state <$ result state
nextWake :: Session link device a value -> Maybe (C.Instant C.Host)
nextWake state
    | isJust (failure state) || isJust (Connection.failure (connection state)) || isJust (result state) = Nothing
    | otherwise = Just (minimum (deadline state : catMaybes [Connection.nextWake (connection state)]))

withConnection :: Connection.Control link device a result -> Control link device a value result
withConnection action = Control $ State.state $ \state ->
    let (value,next) = Connection.run (connection state) action
    in (value,state {connection=next})
stop :: Failure -> Control link device a value ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))
observeTime :: C.Instant C.Host -> Control link device a value (Either (Problem link) ())
observeTime now = do
    observed <- withConnection (Connection.advance now)
    case observed of
        Left problem -> pure (Left (Transport problem))
        Right () -> do
            state <- Control State.get
            if not (isJust (result state)) && now >= deadline state then stop (Expired (deadline state)) else pure ()
            pure (Right ())

service :: C.Instant C.Host -> Replay.Mode -> Control link device a value (Either (Problem link) (Link.Decision link))
service now mode = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right () -> do
            state <- Control State.get
            case failure state of
                Just problem -> pure (Left (Exchange problem))
                Nothing -> do
                    existing <- withConnection (Connection.service now mode)
                    case existing of
                        Right Link.NoOutput | Queued <- phase state -> do
                            sent <- withConnection (Connection.send now (payload state) [] (metadata state))
                            case sent of
                                Right (Link.Emit _) -> Control (State.modify' (\s -> s {phase=AwaitAck now}))
                                _ -> pure ()
                            pure (first Transport sent)
                        _ -> pure (first Transport existing)

complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion -> Control link device a value (Either (Problem link) ())
complete now token outcome = do
    completed <- settle now (Connection.complete now token outcome)
    case completed of Right () | outcome == Link.Failed -> stop WriteFailed; _ -> pure ()
    pure completed

-- Input and callbacks must drain even after connection failure. Validate time
-- in the underlying operation, but assess expiry against the pre-event state:
-- a callback/reply at the deadline must not turn an expired query into success.
settle :: C.Instant C.Host -> Connection.Control link device a (Either (Connection.Problem link) result)
    -> Control link device a value (Either (Problem link) result)
settle now action = do
    before <- Control State.get
    observed <- withConnection action
    case observed of
        Right _ | not (isJust (result before)) && now >= deadline before -> stop (Expired (deadline before))
        _ -> pure ()
    pure (first Transport observed)

receive :: C.Instant C.Host -> ByteString
    -> Control link device a value (Either (Problem link) [Connection.Notice link a])
receive now bytes = do
    received <- settle now (Connection.receive now bytes)
    case received of
        Left problem -> pure (Left problem)
        Right notices -> traverse_ observe notices >> pure (Right notices)
  where
    observe notice = case notice of
        Connection.LinkNotice (Link.Accepted _ _) -> Control (State.modify' (\state ->
            case phase state of AwaitAck issued -> state {phase=AwaitReply issued}; _ -> state))
        Connection.Unparsed body -> do
            state <- Control State.get
            if isJust (failure state) then pure () else
                case Codec.decodeResponse (tags state) body of
                    Left (Codec.UnexpectedResponse _) -> pure ()
                    Left (Codec.UnexpectedObject _ _) -> pure ()
                    Left problem -> stop (Malformed problem)
                    Right value | AwaitReply issued <- phase state ->
                        Control (State.modify' (\s -> s {phase=Answered (Sample issued now value)}))
                    _ -> pure ()
        _ -> pure ()
