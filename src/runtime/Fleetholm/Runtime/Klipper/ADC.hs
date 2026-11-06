{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Provisional periodic acquisition on one exclusively owned connection.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.ADC
    ( Session, Control, run, begin, StartProblem (..), Problem (..), Notice (..), Flow (..)
    , requestStop, result, release, connectionState, failure, nextWake, service, receive, complete
    ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Fleetholm.Backend.Klipper.ADC qualified as ADC
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Query qualified as Query
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

data Flow = Continue | StopSampling deriving (Eq,Show)
data Notice link sensor device a = ConnectionNotice !(Connection.Notice link a)
    | Sample !(ADC.Report sensor device) deriving (Eq,Show)
data StartProblem = NotIdentified | OutstandingCommands !Int | OutstandingWrite
    | Dictionary !D.Problem | Payload !W.FrameProblem deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | Malformed !ADC.Problem
    | MalformedBarrier !Query.Problem | WriteFailed deriving (Eq,Show)
data Phase = Queued | Starting | Sampling | StopQueued | Stopping | Finished deriving (Eq,Show)
data Session link sensor device a = Session
    { transport :: !(Connection.Session link device a), acquisition :: !(ADC.Sampling sensor device)
    , startBody :: !W.Payload, stopBody :: !W.Payload
    , barrier :: !(Query.Tags device (C.Tick device)), metadata :: a
    , phase :: !Phase, failed :: !(Maybe (Problem link)) } deriving (Eq,Show)

-- The input must belong to this configured MCU epoch, with acquisition disabled
-- and previous reports drained. No earlier uptime query may remain outstanding.
-- Firmware has no acquisition-generation ID. ACKs alone cannot establish a
-- fresh generation, and this owner does not infer one from a clock low word.
begin :: ADC.Sampling sensor device -> C.WireTick device -> a -> Connection.Session link device a
    -> Either StartProblem (Session link sensor device a)
begin plan at value connection = do
    dictionary <- maybe (Left NotIdentified) Right (Connection.dictionary connection)
    if Connection.inFlight connection /= 0 then Left (OutstandingCommands (Connection.inFlight connection)) else pure ()
    if Connection.writePending connection then Left OutstandingWrite else pure ()
    tags <- first Dictionary (Query.resolve Query.Uptime dictionary)
    start <- first Payload (W.payload (ADC.encodeStart plan at))
    stop <- first Payload (W.payload (ADC.encodeDisable (ADC.inputOf plan) <> Query.encodeRequest tags))
    pure (Session connection plan start stop tags value Queued Nothing)

newtype Control link sensor device a value = Control (State.State (Session link sensor device a) value)
    deriving newtype (Functor,Applicative,Monad)
run :: Session link sensor device a -> Control link sensor device a value -> (value,Session link sensor device a)
run state (Control action) = State.runState action state
connectionState :: Session link sensor device a -> Connection.Session link device a
connectionState = transport
failure :: Session link sensor device a -> Maybe (Problem link)
failure state = case failed state of
    Just problem -> Just problem
    Nothing -> Transport . Connection.Unavailable <$> Connection.failure (transport state)
result :: Session link sensor device a -> Maybe ()
result state | phase state == Finished && not (isJust (failure state))
    && Connection.inFlight (transport state) == 0 && not (Connection.writePending (transport state)) = Just ()
             | otherwise = Nothing
release :: Session link sensor device a -> Maybe (Connection.Session link device a)
release state = transport state <$ result state
nextWake :: Session link sensor device a -> Maybe (C.Instant C.Host)
nextWake state | isJust (failure state) || isJust (result state) = Nothing
               | otherwise = Connection.nextWake (transport state)

-- Cancellation before issue has no device effect. Once issued, disable and
-- get_uptime share one ordered command payload. Only the uptime reply proves
-- the disable handler ran; a receipt ACK does not finish this operation.
requestStop :: Control link sensor device a ()
requestStop = Control (State.modify' (\state -> state {phase=case phase state of
    Queued -> Finished
    Starting -> StopQueued
    Sampling -> StopQueued
    other -> other}))

withConnection :: Connection.Control link device a value -> Control link sensor device a value
withConnection action = Control $ State.state $ \state ->
    let (value,next) = Connection.run (transport state) action
    in (value,state {transport=next})
latch :: Problem link -> Control link sensor device a ()
latch problem = Control (State.modify' (\state -> case failed state of
    Nothing -> state {failed=Just problem}
    Just _ -> state))

service :: C.Instant C.Host -> Replay.Mode -> Control link sensor device a (Either (Problem link) (Link.Decision link))
service now mode = do
    state <- Control State.get
    case failure state of
        Just problem -> pure (Left problem)
        Nothing -> do
            existing <- withConnection (Connection.service now mode)
            current <- Control State.get
            case existing of
                Right Link.NoOutput | Connection.inFlight (transport current) == 0 ->
                    case phase current of
                        Queued -> send (startBody current) Starting
                        StopQueued -> send (stopBody current) Stopping
                        _ -> pure (Right Link.NoOutput)
                other -> pure (first Transport other)
  where
    send body next = do
        value <- Control (State.gets metadata)
        sent <- withConnection (Connection.send now body [] value)
        case sent of
            Right (Link.Emit _) -> Control (State.modify' (\state -> state {phase=next}))
            _ -> pure ()
        pure (first Transport sent)

complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion
    -> Control link sensor device a (Either (Problem link) ())
complete now token outcome = do
    observed <- withConnection (Connection.complete now token outcome)
    case observed of Right () | outcome == Link.Failed -> latch WriteFailed; _ -> pure ()
    pure (first Transport observed)

-- Reports are emitted to the caller, not accumulated in the session. Preserve
-- all connection notices, including raw input, for the embedding dispatcher.
-- Timeout policy is the runner's; stopping the runner is not a device disable.
receive :: C.Instant C.Host -> ByteString
    -> Control link sensor device a (Either (Problem link) [Notice link sensor device a])
receive now bytes = do
    received <- withConnection (Connection.receive now bytes)
    case received of
        Left problem -> pure (Left (Transport problem))
        Right notices -> Right . concat <$> traverse observe notices
  where
    observe notice = do
        state <- Control State.get
        extra <- if isJust (failure state) then pure [] else case notice of
            Connection.LinkNotice (Link.Accepted _ _) | phase state == Starting -> do
                Control (State.modify' (\s -> s {phase=Sampling}))
                pure []
            Connection.Unparsed body | phase state `elem` [Sampling,StopQueued,Stopping] ->
                case ADC.decode (acquisition state) body of
                    Right report -> pure [Sample report]
                    Left (ADC.WrongTag _) -> stopReply state body
                    Left (ADC.WrongObject _) -> pure []
                    Left problem -> latch (Malformed problem) >> pure []
            _ -> pure []
        pure (ConnectionNotice notice : extra)
    stopReply state body | phase state /= Stopping = pure []
                        | otherwise = case Query.decodeResponse (barrier state) body of
        Right _ -> Control (State.modify' (\s -> s {phase=Finished})) >> pure []
        Left (Query.UnexpectedResponse _) -> pure []
        Left problem -> latch (MalformedBarrier problem) >> pure []
