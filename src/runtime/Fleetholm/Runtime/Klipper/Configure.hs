{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional execution owner for a compiled firmware configuration image.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Configure
    ( Plan (..), fromImage, Attachment (..), Disposition (..), Established (..), Attempt
    , Session, Control, run, begin, StartProblem (..), Problem (..), Failure (..)
    , result, failure, release, nextWake, service, receive, complete
    ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Foldable (traverse_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes, isJust)
import Data.Word (Word16)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

-- These are compiled target-language command frames, not an AST of runtime
-- effects. The producer owns schemas, object numbering, resource admission and
-- identity construction. Creation includes allocation and finalization. All
-- lists contain mutations; only this owner introduces/reissues status queries.
type role Plan nominal
data Plan device = Plan
    { expectedIdentity :: !Config.Identity, create :: ![W.Payload]
    , restart :: ![W.Payload], initialize :: ![W.Payload], reservedMoves :: !Word16
    } deriving (Eq,Show)

-- Preserve the compiler's device parameter at the execution boundary. Raw
-- Plan construction remains available for other explicitly supplied commands.
fromImage :: Word16 -> Image.Image device a -> Plan device
fromImage reserved image = Plan (Image.configurationIdentity image)
    (Image.creation image) (Image.restart image) [] reserved
data Attachment = RequireUnconfigured | AttachMatching deriving (Eq,Show)
data Disposition = Created | Attached deriving (Eq,Show)
-- Established configuration is not homing, physical timing, or motion permission.
data Established = Established !Disposition !Config.Status !Word16 deriving (Eq,Show)
newtype Attempt = Attempt Integer deriving (Eq,Show)

data Purpose = Inspect | Verify !Disposition deriving (Eq,Show)
data QueryEvidence = NoQueryAccepted | QueryAccepted deriving (Eq,Show)
data Waiting = Unsent | AwaitAck !Attempt !QueryEvidence | AwaitResponse !(C.Instant C.Host) deriving (Eq,Show)
data Phase = Query !Purpose !Waiting ![Quantity Time Rational]
    | Mutating !Disposition !(NonEmpty W.Payload) !(Maybe Attempt) | Finished !Established deriving (Eq,Show)
data Failure = Expired !(C.Instant C.Host) | ResponseTimeout | MalformedStatus !Config.Problem
    | TrailingResponse !ByteString
    | AlreadyConfigured !Config.Status | NotConfigured | Shutdown
    | IdentityMismatch !Config.Identity !Config.Identity | InsufficientMoves !Word16 !Word16
    deriving (Eq,Show)
data StartProblem link = NotIdentified | OutstandingCommands !Int | InvalidDeadline
    | Dictionary !Dictionary.Problem | QueryPayload !W.FrameProblem
    | StartTransport !(Connection.Problem link) deriving (Eq,Show)
data Problem link = Transport !(Connection.Problem link) | Configuration !Failure deriving (Eq,Show)

data Session link device a = Session
    { connection :: !(Connection.Session link device (Either Attempt a))
    , plan :: !(Plan device), attachment :: !Attachment, tags :: !(Config.Tags device), queryBody :: !W.Payload
    , phase :: !Phase, serial :: !Integer, deadline :: !(C.Instant C.Host), failed :: !(Maybe Failure)
    } deriving (Eq,Show)

-- Query policy matches the pinned synchronous SerialRetryCommand: initial
-- request plus five fresh retries after ACK-only responses. Mutations never
-- consume this budget; Link alone replays their original delivery identity.
delays :: [Quantity Time Rational]
delays = map (seconds . (/1000)) [10,20,40,80,160]

begin :: Plan device -> Attachment -> C.Instant C.Host -> C.Instant C.Host
    -> Connection.Session link device (Either Attempt a) -> Either (StartProblem link) (Session link device a)
begin image policy now expires transport = do
    if expires <= now then Left InvalidDeadline else Right ()
    dictionary <- maybe (Left NotIdentified) Right (Connection.dictionary transport)
    if Connection.inFlight transport /= 0 then Left (OutstandingCommands (Connection.inFlight transport)) else Right ()
    schemas <- first Dictionary (Config.resolve dictionary)
    body <- first QueryPayload (W.payload (Config.encodeCommand schemas Config.GetConfig))
    let (advanced,observed) = Connection.run transport (Connection.advance now)
    first StartTransport advanced
    pure (Session observed image policy schemas body (Query Inspect Unsent delays) 0 expires Nothing)

newtype Control link device a result = Control (State.State (Session link device a) result)
    deriving newtype (Functor,Applicative,Monad)
run :: Session link device a -> Control link device a result -> (result,Session link device a)
run state (Control action) = State.runState action state

failure :: Session link device a -> Maybe Failure
failure = failed

result :: Session link device a -> Maybe Established
result state | isJust (failure state) || isJust (Connection.failure (connection state))
                || Connection.inFlight (connection state) /= 0 = Nothing
             | Finished value <- phase state = Just value
             | otherwise = Nothing

-- The same connection is returned, including any still-outstanding driver
-- callback. No link sequence, receive decoder or replay state is reconstructed.
release :: Session link device a -> Maybe (Connection.Session link device (Either Attempt a))
release state = connection state <$ result state

nextWake :: Session link device a -> Maybe (C.Instant C.Host)
nextWake state
    | isJust (failure state) || isJust (Connection.failure (connection state)) || isJust (result state) = Nothing
    | otherwise = Just (minimum (deadline state : catMaybes [Connection.nextWake transport,queryWake]))
  where
    transport = connection state
    queryWake | Connection.writePending transport || Connection.inFlight transport /= 0 = Nothing
              | Query _ (AwaitResponse at) _ <- phase state = Just at
              | otherwise = Nothing

withConnection :: Connection.Control link device (Either Attempt a) value -> Control link device a value
withConnection action = Control $ State.state $ \state ->
    let (value,next) = Connection.run (connection state) action
    in (value,state {connection=next})

stop :: Failure -> Control link device a ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))

observeTime :: C.Instant C.Host -> Control link device a (Either (Problem link) ())
observeTime now = do
    advanced <- withConnection (Connection.advance now)
    case advanced of
        Left problem -> pure (Left (Transport problem))
        Right () -> do
            state <- Control State.get
            if not (isJust (result state)) && now >= deadline state then stop (Expired (deadline state)) else pure ()
            pure (Right ())

-- Existing physical writes/replay have priority. A new original is committed
-- to the configuration phase only when Connection.send actually emits it.
service :: C.Instant C.Host -> Replay.Mode -> Control link device a (Either (Problem link) (Link.Decision link))
service now mode = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right () -> do
            state <- Control State.get
            case failure state of
                Just problem -> pure (Left (Configuration problem))
                Nothing -> do
                    existing <- withConnection (Connection.service now mode)
                    case existing of
                        Right Link.NoOutput -> publish
                        _ -> pure (first Transport existing)
  where
    publish = do
        state <- Control State.get
        if Connection.inFlight (connection state) /= 0 then pure (Right Link.NoOutput) else
            case offer state of
                Left problem -> stop problem >> pure (Left (Configuration problem))
                Right Nothing -> pure (Right Link.NoOutput)
                Right (Just (body,next)) -> do
                    sent <- withConnection (Connection.send now body [] (Left (Attempt (serial state))))
                    case sent of
                        Right (Link.Emit _) -> Control (State.modify' (\s -> s {phase=next,serial=serial s+1}))
                        _ -> pure ()
                    pure (first Transport sent)
    offer state = case phase state of
        Query purpose Unsent remaining -> query state purpose remaining NoQueryAccepted
        Query purpose (AwaitResponse at) remaining | now >= at -> case remaining of
            [] -> Left ResponseTimeout
            _:rest -> query state purpose rest QueryAccepted
        Mutating disposition bodies@(body :| _) Nothing -> Right (Just (body,Mutating disposition bodies (Just (Attempt (serial state)))))
        _ -> Right Nothing
    query state purpose remaining evidence = Right (Just
        (queryBody state,Query purpose (AwaitAck (Attempt (serial state)) evidence) remaining))

complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion -> Control link device a (Either (Problem link) ())
complete now token outcome = settle now (Connection.complete now token outcome)

-- Drain connection events after failure without making a final response or
-- callback at the deadline retroactively timely.
settle :: C.Instant C.Host
    -> Connection.Control link device (Either Attempt a) (Either (Connection.Problem link) value)
    -> Control link device a (Either (Problem link) value)
settle now action = do
    before <- Control State.get
    observed <- withConnection action
    case observed of
        Right _ | not (isJust (result before)) && now >= deadline before -> stop (Expired (deadline before))
        _ -> pure ()
    pure (first Transport observed)

-- Preserve the complete connection notice stream for the embedding caller.
-- A whole batch is consumed before another service decision: final-attempt ACK
-- and status in the same batch must not be mistaken for response exhaustion.
receive :: C.Instant C.Host -> ByteString
    -> Control link device a (Either (Problem link) [Connection.Notice link (Either Attempt a)])
receive now bytes = do
    received <- settle now (Connection.receive now bytes)
    case received of
        Left problem -> pure (Left problem)
        Right notices -> traverse_ observe notices >> pure (Right notices)
  where
    observe notice = do
        state <- Control State.get
        if isJust (failure state) then pure () else case notice of
            Connection.LinkNotice (Link.Accepted _ (Left token)) -> Control (State.modify' (acknowledge token))
            Connection.Unparsed body -> consume body
            _ -> pure ()
    acknowledge token state = case phase state of
        Query purpose (AwaitAck expected _) remaining | token == expected ->
            state {phase=Query purpose (AwaitResponse (C.after (case remaining of [] -> seconds 0; delay:_ -> delay) now)) remaining}
        Mutating disposition (_ :| rest) (Just expected) | token == expected -> state {phase=mutations disposition rest}
        _ -> state
    consume body | B.null body = pure ()
                 | otherwise = do
                    state <- Control State.get
                    case phase state of
                        Query purpose waiting _ | eligible waiting && not (isJust (failure state)) ->
                            case Config.decodeStatus (tags state) body of
                                Left (Config.UnexpectedResponse _) -> pure ()
                                Left problem -> stop (MalformedStatus problem)
                                Right (status,rest)
                                    | not (B.null rest) -> stop (TrailingResponse rest)
                                    | otherwise -> case transition state purpose status of
                                        Left problem -> stop problem
                                        Right next -> Control (State.modify' (\s -> s {phase=next}))
                        _ -> pure ()

-- Sending the first query is insufficient: a queued status at the previous
-- receive frontier cannot answer it. Once a query in this phase is accepted,
-- a late response remains useful while a fresh retry awaits its own ACK.
eligible :: Waiting -> Bool
eligible (AwaitResponse _) = True
eligible (AwaitAck _ QueryAccepted) = True
eligible _ = False

mutations :: Disposition -> [W.Payload] -> Phase
mutations disposition [] = Query (Verify disposition) Unsent delays
mutations disposition (body:rest) = Mutating disposition (body :| rest) Nothing

transition :: Session link device a -> Purpose -> Config.Status -> Either Failure Phase
transition state purpose status
    | Config.shutdown status = Left Shutdown
    | otherwise = case purpose of
        Inspect
            | not (Config.configured status) -> Right (mutations Created (create image ++ initialize image))
            | attachment state == RequireUnconfigured -> Left (AlreadyConfigured status)
            | actual /= wanted -> Left (IdentityMismatch wanted actual)
            | otherwise -> Right (mutations Attached (restart image ++ initialize image))
        Verify disposition
            | not (Config.configured status) -> Left NotConfigured
            | actual /= wanted -> Left (IdentityMismatch wanted actual)
            | available < reservedMoves image -> Left (InsufficientMoves (reservedMoves image) available)
            | otherwise -> Right (Finished (Established disposition status (available-reservedMoves image)))
  where
    image = plan state
    wanted = expectedIdentity image
    actual = Config.configurationIdentity status
    available = Config.moveCount status
