{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Provisional single UART exchange on the established connection.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.UART
    ( Session, Control, run, begin, StartProblem (..), Problem (..), Failure (..)
    , result, failure, release, nextWake, service, receive, complete
    ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Foldable (traverse_)
import Data.Maybe (catMaybes, isJust)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.TMCUART qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Driver.TMC2209 qualified as Chip
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

data Failure = Expired !(C.Instant C.Host) | Malformed !Codec.Problem | WriteFailed deriving (Eq,Show)
data StartProblem link = NotIdentified | InvalidDeadline | OutstandingCommands !Int | OutstandingWrite
    | Dictionary !D.Problem | Payload !W.FrameProblem | StartTransport !(Connection.Problem link) deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | Exchange !Failure deriving (Eq,Show)
data Phase = Queued | AwaitAck | AwaitReply | Answered !ByteString deriving (Eq,Show)
data Session link device a = Session
    { connection :: !(Connection.Session link device a), target :: !(Codec.Bus device)
    , request :: !Chip.Request, tags :: !(Codec.Tags device), payload :: !W.Payload, metadata :: a
    , phase :: !Phase, deadline :: !(C.Instant C.Host), failed :: !(Maybe Failure)
    } deriving (Eq,Show)

-- The caller transfers exclusive connection ownership and attests that this bus
-- has no earlier UART operation outstanding. Idle host-frame credit alone cannot
-- prove that precondition. No fresh application retry is issued: Link owns replay
-- of the original command. An uncertain/failed exchange cannot release a healthy
-- connection through this API; reset/recovery requires a separate contract.
begin :: Codec.Bus device -> Chip.Request -> a -> C.Instant C.Host -> C.Instant C.Host
    -> Connection.Session link device a -> Either (StartProblem link) (Session link device a)
begin bus command value now expires transport = do
    if expires <= now then Left InvalidDeadline else pure ()
    dictionary <- maybe (Left NotIdentified) Right (Connection.dictionary transport)
    if Connection.inFlight transport /= 0 then Left (OutstandingCommands (Connection.inFlight transport)) else pure ()
    if Connection.writePending transport then Left OutstandingWrite else pure ()
    schemas <- first Dictionary (Codec.resolve dictionary)
    body <- first Payload (W.payload (Codec.encodeRequest schemas bus command))
    let (advanced,observed) = Connection.run transport (Connection.advance now)
    first StartTransport advanced
    pure (Session observed bus command schemas body value Queued expires Nothing)

newtype Control link device a value = Control (State.State (Session link device a) value)
    deriving newtype (Functor,Applicative,Monad)
run :: Session link device a -> Control link device a value -> (value,Session link device a)
run state (Control action) = State.runState action state
failure :: Session link device a -> Maybe Failure
failure = failed
result :: Session link device a -> Maybe ByteString
result state
    | isJust (failure state) || Connection.inFlight (connection state) /= 0 || Connection.writePending (connection state) = Nothing
    | Answered bytes <- phase state = Just bytes
    | otherwise = Nothing
release :: Session link device a -> Maybe (Connection.Session link device a)
release state = connection state <$ result state
nextWake :: Session link device a -> Maybe (C.Instant C.Host)
nextWake state
    | isJust (failure state) || isJust (result state) = Nothing
    | otherwise = Just (minimum (deadline state : catMaybes [Connection.nextWake (connection state)]))

withConnection :: Connection.Control link device a value -> Control link device a value
withConnection action = Control $ State.state $ \state ->
    let (value,next) = Connection.run (connection state) action
    in (value,state {connection=next})
stop :: Failure -> Control link device a ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))
observeTime :: C.Instant C.Host -> Control link device a (Either (Problem link) ())
observeTime now = do
    observed <- withConnection (Connection.advance now)
    case observed of
        Left problem -> pure (Left (Transport problem))
        Right () -> do
            state <- Control State.get
            if not (isJust (result state)) && now >= deadline state then stop (Expired (deadline state)) else pure ()
            pure (Right ())

service :: C.Instant C.Host -> Replay.Mode -> Control link device a (Either (Problem link) (Link.Decision link))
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
                        Right Link.NoOutput -> do
                            current <- Control State.get
                            if phase current /= Queued then pure (Right Link.NoOutput) else do
                                sent <- withConnection (Connection.send now (payload current) [] (metadata current))
                                case sent of
                                    Right (Link.Emit _) -> Control (State.modify' (\s -> s {phase=AwaitAck}))
                                    _ -> pure ()
                                pure (first Transport sent)
                        _ -> pure (first Transport existing)

complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion -> Control link device a (Either (Problem link) ())
complete now identifier outcome = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right () -> do
            completed <- withConnection (Connection.complete now identifier outcome)
            case completed of Right () | outcome == Link.Failed -> stop WriteFailed; _ -> pure ()
            pure (first Transport completed)

-- ACKs and UART completion are distinct. The connection emits acceptance before
-- payloads from the same frame. Earlier unaccepted payloads cannot answer this
-- request. All notices remain available to the embedding response dispatcher.
receive :: C.Instant C.Host -> ByteString -> Control link device a (Either (Problem link) [Connection.Notice link a])
receive now bytes = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right () -> do
            received <- withConnection (Connection.receive now bytes)
            case received of
                Left problem -> pure (Left (Transport problem))
                Right notices -> traverse_ observe notices >> pure (Right notices)
  where
    observe notice = case notice of
        Connection.LinkNotice (Link.Accepted _ _) -> Control (State.modify' (\state ->
            if phase state == AwaitAck then state {phase=AwaitReply} else state))
        Connection.Unparsed body -> consume body
        _ -> pure ()
    consume body | B.null body = pure ()
                 | otherwise = do
                    state <- Control State.get
                    if isJust (failure state) then pure () else case Codec.decodeEnvelope (tags state) body of
                        Left (Codec.UnexpectedTag _) -> pure ()
                        Left problem -> stop (Malformed problem)
                        Right (response@(Codec.Response bus _),rest) -> do
                            if bus == target state && phase state == AwaitReply then
                                case Codec.decodeData (request state) response of
                                    Left problem -> stop (Malformed problem)
                                    Right raw -> Control (State.modify' (\s -> s {phase=Answered raw}))
                                else pure ()
                            consume rest
