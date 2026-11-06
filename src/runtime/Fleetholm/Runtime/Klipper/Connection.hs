{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Identification, application traffic, and terminal firmware reports on one link.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Connection
    ( Session, Control, run, start, discover, startBuffered, discoverBuffered, dictionary, failure, inFlight, reservedBytes, writePending, nextWake, advance
    , StartProblem (..), Failure (..), Problem (..), Notice (..), service, send, receive, complete
    ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Maybe (catMaybes, isJust)
import Fleetholm.Backend.Klipper.Dictionary (Dictionary)
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Identify qualified as Codec
import Fleetholm.Backend.Klipper.Shutdown qualified as Shutdown
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Dispatch qualified as D
import Fleetholm.Runtime.Identify.Exchange qualified as E
import Fleetholm.Runtime.Link qualified as L
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RT
import Fleetholm.Runtime.Transmission qualified as X

data Traffic a = Bootstrap !E.Attempt | Application a deriving (Eq, Show)
data Failure = Exchange !E.Problem | Malformed !Codec.Problem | BootstrapPayload !W.FrameProblem
    | TrailingResponse !ByteString | StartupExpired !(C.Instant C.Host)
    | ShutdownSchema !Dictionary.Problem | DeviceShutdown !Shutdown.Event
    | MalformedFirmware !Shutdown.Problem
    deriving (Eq, Show)
data StartProblem = DeadlineNotAfterStart !(C.Instant C.Host) !(C.Instant C.Host) deriving (Eq, Show)
data Problem link = Transport !(L.Problem link) | Unavailable !Failure | NotIdentified
    deriving (Eq, Show)
data Notice link a = LinkNotice !(L.Notice link a) | Unparsed !ByteString
    | Identified !Dictionary | Failed !Failure | ShutdownReported !Shutdown.Event deriving (Eq, Show)

data Session link device a = Session
    { transport :: !(L.Session link device (Traffic a))
    , exchange :: !E.Exchange, failed :: !(Maybe Failure), startupDeadline :: !(C.Instant C.Host)
    , shutdownTags :: !(Maybe Shutdown.Tags)
    } deriving (Eq, Show)

-- The physical connection and initial peer sequence must already be established.
-- Identification does not reset this link's sequence, replay or timing history.
-- The deadline is caller policy, not a duration inferred from link timing.
-- Identification must finish strictly before it; successful discovery removes
-- this deadline from subsequent application traffic.
start :: R.Limits -> W.Sequence -> X.BitRate -> RT.Config -> C.Instant C.Host -> C.Instant C.Host
    -> Either StartProblem (Session link device a)
start limits sequence0 rate timing now deadline
    | deadline <= now = Left (DeadlineNotAfterStart now deadline)
    | otherwise = Right (Session (L.start limits sequence0 rate timing now) E.start Nothing deadline Nothing)

-- Open transport, unknown peer sequence. The chosen seed labels empty probes;
-- it is not a claimed initial sequence. Discovery and identification share the
-- same deadline, decoder and physical-write owner.
discover :: R.Limits -> W.Sequence -> X.BitRate -> RT.Config -> C.Instant C.Host -> C.Instant C.Host
    -> Either StartProblem (Session link device a)
discover limits seed rate timing now deadline = do
    state <- start limits seed rate timing now deadline
    pure state {transport=L.discover limits seed rate timing now}

-- Buffered drivers attest submission, not timed transmission. All subsequent
-- application sends inherit Link's rejection of delivery-window guarantees.
startBuffered, discoverBuffered :: R.Limits -> W.Sequence -> X.BitRate -> RT.Config -> C.Instant C.Host -> C.Instant C.Host
    -> Either StartProblem (Session link device a)
startBuffered limits seed rate timing now deadline = do
    state <- start limits seed rate timing now deadline
    pure state {transport=L.startBuffered limits seed rate timing now}
discoverBuffered limits seed rate timing now deadline = do
    state <- start limits seed rate timing now deadline
    pure state {transport=L.discoverBuffered limits seed rate timing now}

newtype Control link device a result = Control (State.State (Session link device a) result)
    deriving newtype (Functor, Applicative, Monad)
run :: Session link device a -> Control link device a result -> (result,Session link device a)
run state (Control action) = State.runState action state

dictionary :: Session link device a -> Maybe Dictionary
dictionary = E.result . exchange
failure :: Session link device a -> Maybe Failure
failure = failed
inFlight :: Session link device a -> Int
inFlight = length . L.pending . transport
reservedBytes :: Session link device a -> Int
reservedBytes = L.reservedBytes . transport

writePending :: Session link device a -> Bool
writePending = isJust . L.activeOutput . transport

-- Composed protocol owners observe time without publishing transport work.
-- Link remains the sole monotone clock owner.
advance :: C.Instant C.Host -> Control link device a (Either (Problem link) ())
advance now = guarded now (pure (Right ()))

nextWake :: Session link device a -> Maybe (C.Instant C.Host)
nextWake state
    | isJust (failure state) = Nothing
    | otherwise = case catMaybes (startupWake : publicationWakes) of
        [] -> Nothing
        times -> Just (minimum times)
  where
    link = transport state
    startupWake = if isJust (dictionary state) then Nothing else Just (startupDeadline state)
    -- Expiry remains observable even if a driver callback never arrives. It
    -- cannot start another write; transmission timers still wait for completion.
    publicationWakes | isJust (L.stopped link) || isJust (L.activeOutput link) = []
                     | otherwise = [linkWake,E.nextWake (exchange state)]
    linkWake = case L.nextWake link of
        Just (L.WriteWake time) -> Just time
        Just (L.RetryWake time _) -> Just time
        Just (L.ProbeWake time) -> Just time
        Nothing -> Nothing

withLink :: L.Control link device (Traffic a) result -> Control link device a result
withLink action = Control $ State.state $ \state ->
    let (value,next) = L.run (transport state) action
    in (value,state {transport=next})

guarded :: C.Instant C.Host -> Control link device a (Either (Problem link) result)
    -> Control link device a (Either (Problem link) result)
guarded now action = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right _ -> do
            stopped <- Control (State.gets failure)
            maybe action (pure . Left . Unavailable) stopped

-- Keep one monotone time owner in Link. Expiry is checked before processing
-- application data or emitting transport work, including at the exact boundary.
-- The result identifies only a newly latched expiry, for one receive notice.
observeTime :: C.Instant C.Host -> Control link device a (Either (Problem link) (Maybe Failure))
observeTime now = do
    advanced <- withLink (L.advance now)
    case advanced of
        Left problem -> pure (Left (Transport problem))
        Right () -> do
            state <- Control State.get
            if not (isJust (failure state)) && not (isJust (dictionary state)) && now >= startupDeadline state
                then do
                    let problem = StartupExpired (startupDeadline state)
                    stop problem
                    pure (Right (Just problem))
                else pure (Right Nothing)

stop :: Failure -> Control link device a ()
stop problem = Control (State.modify' (\state -> if isJust (failure state) then state else state {failed=Just problem}))

-- Existing transport work has priority. A new chunk waits for outstanding
-- bootstrap frames to retire; response progress alone is not link credit.
service :: C.Instant C.Host -> Replay.Mode -> Control link device a (Either (Problem link) (L.Decision link))
service now mode = guarded now $ do
    existing <- withLink (L.service now mode)
    case existing of
        Right L.NoOutput -> do
            state <- Control State.get
            if not (L.sequenceKnown (transport state)) || inFlight state /= 0 then pure (Right L.NoOutput) else
                case prepare (exchange state) of
                    Left problem -> stop problem >> pure (Left (Unavailable problem))
                    Right Nothing -> pure (Right L.NoOutput)
                    Right (Just (token,body,next)) -> do
                        sent <- withLink (L.send now body [] (Bootstrap token))
                        case sent of
                            Right (L.Emit _) -> Control (State.modify' (\s -> s {exchange=next}))
                            _ -> pure ()
                        pure (first Transport sent)
        _ -> pure (first Transport existing)
  where
    prepare state = do
        offered <- first Exchange (E.request now state)
        traverse (\(token,request) -> do
            body <- first BootstrapPayload (W.payload (Codec.encodeRequest request))
            next <- first Exchange (E.submitted now token state)
            pure (token,body,next)) offered

-- Like Link.send, this attempts an original publication without owning an
-- application queue. Callers service existing work before publishing originals.
-- Identification readiness is not machine configuration or motion permission.
send :: C.Instant C.Host -> W.Payload -> [D.Window device] -> a
    -> Control link device a (Either (Problem link) (L.Decision link))
send now body bounds metadata = guarded now $ do
    ready <- Control (State.gets (isJust . dictionary))
    if ready then first Transport <$> withLink (L.send now body bounds (Application metadata))
        else pure (Left NotIdentified)

-- Completion remains available after connection failure: a driver may
-- still owe a callback. Failed writes retain Link's normal recovery semantics.
complete :: C.Instant C.Host -> L.WriteId link -> L.Completion -> Control link device a (Either (Problem link) ())
complete now token outcome = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right _ -> first Transport <$> withLink (L.complete now token outcome)

-- Process the entire batch before returning control. Identification errors and
-- terminal firmware reports latch failure without losing the link's already-
-- applied acknowledgement effects. Before schema acquisition, non-bootstrap
-- payloads remain opaque: their numeric tags alone do not identify a shutdown.
receive :: C.Instant C.Host -> ByteString -> Control link device a (Either (Problem link) [Notice link a])
receive now bytes = do
    observed <- observeTime now
    case observed of
        Left problem -> pure (Left problem)
        Right expired -> do
            received <- withLink (L.receive now bytes)
            case received of
                Left problem -> pure (Left (Transport problem))
                Right notices -> do
                    processed <- concat <$> traverse observe notices
                    pure (Right (maybe [] (pure . Failed) expired ++ processed))
  where
    observe notice = case notice of
        L.Accepted _ (Bootstrap token) -> do
            Control (State.modify' (\state -> state {exchange=E.acknowledge now token (exchange state)}))
            pure []
        L.NotificationReady _ (Bootstrap _) -> pure []
        L.Accepted ticket (Application value) -> pure [LinkNotice (L.Accepted ticket value)]
        L.NotificationReady ticket (Application value) -> pure [LinkNotice (L.NotificationReady ticket value)]
        L.Response payload -> consume (W.payloadBytes payload)
        L.Framing event -> pure [LinkNotice (L.Framing event)]
        L.InvalidFrame offset problem -> pure [LinkNotice (L.InvalidFrame offset problem)]
        L.InvalidTiming problem -> pure [LinkNotice (L.InvalidTiming problem)]
        L.SequenceEstablished sequence' -> pure [LinkNotice (L.SequenceEstablished sequence')]
    consume bytes'
        | B.null bytes' = pure []
        | otherwise = do
            state <- Control State.get
            case shutdownTags state of
                Just tags -> case Shutdown.decodeResponse tags bytes' of
                    Left problem -> reject (MalformedFirmware problem)
                    Right Nothing -> pure [Unparsed bytes']
                    Right (Just event) -> do
                        notices <- reject (DeviceShutdown event)
                        pure (ShutdownReported event : notices)
                Nothing -> identify state bytes'
    identify state bytes' =
        if isJust (failure state) || isJust (dictionary state) then pure [Unparsed bytes'] else
            case Codec.decodeResponse bytes' of
                Left (Codec.UnexpectedTag _) -> pure [Unparsed bytes']
                Left problem -> reject (Malformed problem)
                Right (response,rest)
                    | not (B.null rest) -> reject (TrailingResponse rest)
                    | otherwise -> case E.receive response (exchange state) of
                        Left problem -> reject (Exchange problem)
                        Right next -> do
                            Control (State.modify' (\s -> s {exchange=next}))
                            case E.result next of
                                Nothing -> pure []
                                Just acquired -> case Shutdown.resolve acquired of
                                    Left problem -> reject (ShutdownSchema problem)
                                    Right tags -> do
                                        Control (State.modify' (\s -> s {shutdownTags=Just tags}))
                                        pure [Identified acquired]
    reject problem = do
        previous <- Control (State.gets failure)
        stop problem
        pure (if isJust previous then [] else [Failed problem])
