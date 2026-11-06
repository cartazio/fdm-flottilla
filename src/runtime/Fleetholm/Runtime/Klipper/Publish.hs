{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- FIFO publication on the connection established during startup.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Publish
    ( Session, Control, run, begin, Completion (..), StartProblem (..), Problem (..)
    , unissued, enqueue, withdraw, inFlight, failure, result, release, nextWake, advance, service, receive, complete ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.ByteString (ByteString)
import Data.Maybe (isJust)
import Fleetholm.Clock qualified as C
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Runtime.Dispatch qualified as Dispatch
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Reliable qualified as Reliable

data StartProblem link = NotIdentified | OutstandingCommands !Int | OutstandingWrite
    | StartTransport !(Connection.Problem link) deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | WriteFailed deriving (Eq,Show)
-- Acceptance may precede the last command handler's return. Processing waits
-- for the firmware notification frontier; neither means scheduled motion ended.
data Completion = Accepted | Processed deriving (Eq,Show)
data Session link device a = Session
    { connection :: !(Connection.Session link device a), queue :: !(Outbox.Outbox device a)
    , completion :: !Completion, failed :: !(Maybe (Problem link)) } deriving (Eq,Show)

-- Takes exclusive ownership of a settled connection. The caller has already
-- admitted device resources and selected publication order and timing windows.
-- This owner does not reinterpret source barriers or infer motion permission.
begin :: Completion -> C.Instant C.Host -> Outbox.Outbox device a -> Connection.Session link device a
    -> Either (StartProblem link) (Session link device a)
begin criterion now outbox transport = do
    maybe (Left NotIdentified) (const (Right ())) (Connection.dictionary transport)
    if Connection.inFlight transport /= 0 then Left (OutstandingCommands (Connection.inFlight transport)) else pure ()
    if Connection.writePending transport then Left OutstandingWrite else pure ()
    let (observed,next) = Connection.run transport (Connection.advance now)
    either (Left . StartTransport) (const (Right (Session next outbox criterion Nothing))) observed

newtype Control link device a value = Control (State.State (Session link device a) value)
    deriving newtype (Functor,Applicative,Monad)
run :: Session link device a -> Control link device a value -> (value,Session link device a)
run state (Control action) = State.runState action state
unissued :: Session link device a -> Outbox.Outbox device a
unissued = queue
-- Append ORIGINAL, already-admitted work. The embedding application owns the
-- bounded admission policy and resource reservations. No replay entry changes,
-- and an expired/failed publication still retains its unissued suffix.
enqueue :: W.Payload -> [Dispatch.Window device] -> a -> Control link device a ()
enqueue body windows metadata = Control (State.modify' (\state ->
    state {queue=Outbox.enqueue body windows metadata (queue state)}))
-- Transfer only work that has never been issued back to the caller. Issued
-- entries, replay and callbacks remain owned here and still gate completion.
withdraw :: Control link device a (Outbox.Outbox device a)
withdraw = Control $ State.state $ \state -> (queue state,state {queue=Outbox.empty})
inFlight :: Session link device a -> Int
inFlight = Connection.inFlight . connection
failure :: Session link device a -> Maybe (Problem link)
failure = failed

-- Every reserved ledger entry awaits acceptance or processing notification.
-- Thus zero reserved bytes certifies the stronger frontier without maintaining
-- another counter that could disagree with Link. Local callbacks must also settle.
result :: Session link device a -> Maybe ()
result state
    | isJust (failure state) || isJust (Connection.failure (connection state)) || not (null (Outbox.pending (queue state)))
        || inFlight state /= 0 || Connection.writePending (connection state) = Nothing
    | completion state == Processed && Connection.reservedBytes (connection state) /= 0 = Nothing
    | otherwise = Just ()
release :: Session link device a -> Maybe (Connection.Session link device a)
release state = connection state <$ result state
nextWake :: Session link device a -> Maybe (C.Instant C.Host)
nextWake state | isJust (failure state) || isJust (result state) = Nothing
               | otherwise = Connection.nextWake (connection state)

withConnection :: Connection.Control link device a value -> Control link device a value
withConnection action = Control $ State.state $ \state ->
    let (value,next) = Connection.run (connection state) action
    in (value,state {connection=next})
stop :: Problem link -> Control link device a ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))
record :: Either (Connection.Problem link) value -> Control link device a (Either (Problem link) value)
record (Left problem) = stop (Transport problem) >> pure (Left (Transport problem))
record (Right value) = pure (Right value)

-- Observe monotone time without issuing a command. Composed owners use this
-- before applying their own deadlines, with Link retaining clock authority.
advance :: C.Instant C.Host -> Control link device a (Either (Problem link) ())
advance now = withConnection (Connection.advance now) >>= record

service :: C.Instant C.Host -> Replay.Mode -> Control link device a (Either (Problem link) (Link.Decision link))
service now mode = do
    stopped <- Control (State.gets failure)
    case stopped of
        Just problem -> pure (Left problem)
        Nothing -> do
            existing <- withConnection (Connection.service now mode)
            case existing of
                Right Link.NoOutput -> do
                    outbox <- Control (State.gets queue)
                    (offered,remaining) <- withConnection (Outbox.publishWith (Connection.send now) outbox)
                    Control (State.modify' (\state -> state {queue=remaining}))
                    reserved <- Control (State.gets (Connection.reservedBytes . connection))
                    case offered of
                        -- A response may accept the last frame without releasing
                        -- its bytes. Wait for credit unless this head cannot fit
                        -- even an empty ledger. Rejected sends reserve no bytes.
                        Left (Connection.Transport (Link.Credit problems))
                            | all (canWait reserved) problems -> pure (Right Link.NoOutput)
                        _ -> record offered
                _ -> record existing
  where
    canWait _ Reliable.OutstandingFrameLimit = True
    canWait reserved (Reliable.OutstandingByteLimit needed capacity) = needed - reserved <= capacity

-- Input and callbacks still settle link obligations after publication failure.
receive :: C.Instant C.Host -> ByteString -> Control link device a (Either (Problem link) [Connection.Notice link a])
receive now bytes = withConnection (Connection.receive now bytes) >>= record
complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion -> Control link device a (Either (Problem link) ())
complete now token outcome = do
    completed <- withConnection (Connection.complete now token outcome)
    case completed of Right () | outcome == Link.Failed -> stop WriteFailed; _ -> pure ()
    record completed
