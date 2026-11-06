{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RoleAnnotations #-}
-- Serially owned transport computations; no device I/O. Author: Carter Schonwald
module Fleetholm.Runtime.Link
    ( Session, start, startBuffered, discover, discoverBuffered, sequenceKnown, Control, run, pending, reservedBytes, estimate, stopped, activeOutput, nextWake, Wake (..)
    , Output, WriteId, identifier, bytes, begins, finishes, Decision (..), Completion (..)
    , ServiceMode (..), serviceMode
    , Problem (..), Notice (..), advance, send, receive, retry, continue, service, complete
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Dispatch qualified as D
import Fleetholm.Mechanics
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Replay qualified as P
import Fleetholm.Runtime.Retry qualified as T
import Fleetholm.Runtime.RoundTrip qualified as E
import Fleetholm.Runtime.Stream qualified as S
import Fleetholm.Runtime.Transmission qualified as X
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (foldM)
import Control.Monad.Trans.State.Strict qualified as State
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isJust)
import Data.Sequence qualified as Q

data Item device a = Item a [D.Window device] deriving (Eq, Show)
value :: Item device a -> a
value (Item a _) = a
windows :: Item device a -> [D.Window device]
windows (Item _ ws) = ws

type role WriteId nominal
newtype WriteId link = WriteId Integer deriving (Eq, Ord, Show)
type role Output nominal
data ServiceMode = Scheduled | Buffered deriving (Eq, Show)
data Output link = Output !(WriteId link) !ByteString !(C.Instant C.Host) !(C.Instant C.Host) !ServiceMode deriving (Eq, Show)
identifier :: Output link -> WriteId link
identifier (Output i _ _ _ _) = i
bytes :: Output link -> ByteString
bytes (Output _ b _ _ _) = b
serviceMode :: Output link -> ServiceMode
serviceMode (Output _ _ _ _ contract) = contract
-- Planned interval. Buffered mode uses this only for nominal retry/pacing
-- policy; neither endpoint is evidence of physical transmission.
begins, finishes :: Output link -> C.Instant C.Host
begins (Output _ _ t _ _) = t
finishes (Output _ _ _ t _) = t

data Decision link = Emit !(Output link) | WaitUntil !(C.Instant C.Host) | AwaitCompletion | NoOutput deriving (Eq, Show)
-- Written attests that the declared start/service contract was met. Its callback
-- may arrive later. Submitted attests only ordered acceptance by a buffered
-- driver. Each session selects one contract for its entire lifetime.
data Completion = Written | Submitted | Failed deriving (Eq, Show)
data Wake link = WriteWake !(C.Instant C.Host) | RetryWake !(C.Instant C.Host) !(T.Alarm link)
    | ProbeWake !(C.Instant C.Host) deriving (Eq, Show)
data Problem link = ClockRegressed !(C.Instant C.Host) !(C.Instant C.Host)
    | Credit !(NonEmpty R.IssueProblem) | Timing !D.Conflict | ReplayTiming !(P.Failure link)
    | RetryRejected !T.Problem | RecoveryRequired | StaleCompletion
    | CompletionTooEarly !(C.Instant C.Host) | CompletionMismatch | UnverifiedTiming
    | OutputSuspended | SequenceUnknown deriving (Eq, Show)
data Notice link a = Accepted !(R.Ticket link) a | NotificationReady !(R.Ticket link) a
    | Response !W.Payload | Framing !S.Event | InvalidFrame !Integer !R.ReceiveProblem
    | InvalidTiming !E.SampleProblem | SequenceEstablished !W.Sequence deriving (Eq, Show)

-- Nothing means no probe has yet been issued. Once known, sequence discovery
-- cannot be re-entered during this link lifetime.
data SequenceState = Known | Seeking !R.Limits !W.Sequence !(Maybe (C.Instant C.Host)) deriving (Eq, Show)

-- Entry offsets are relative to this write's actual start. A sync-only paced
-- part has no entries; a contiguous replay part contains all original entries.
data Part link device a = Part !(C.Instant C.Host) !ByteString !(Quantity Time Rational)
    ![(R.Entry link (Item device a),Quantity Time Rational)] !Bool deriving (Eq, Show)

type role Session nominal nominal representational
data Session link device a = Session
    { ledgerState :: !(R.State link (Item device a)), decoderState :: !S.State
    , timingState :: !E.Estimate, samplingState :: !(E.Sampling link), retryState :: !(T.State link)
    , bitRate :: !X.BitRate, observedTime :: !(C.Instant C.Host), nextIdentifier :: !Integer
    , activeWrite :: !(Maybe (Output link,Part link device a)), queued :: ![Part link device a]
    , needsSync :: !Bool, deferredRetry :: !(Maybe (C.Instant C.Host)), halted :: !(Maybe (Problem link))
    , sequenceState :: !SequenceState
    , serviceContract :: !ServiceMode
    } deriving (Eq, Show)

-- Established connection only; one continuous owner history per link lifetime.
start :: R.Limits -> W.Sequence -> X.BitRate -> E.Config -> C.Instant C.Host -> Session link device a
start limits sequence' rate config now = Session (R.start limits sequence') S.empty
    (E.start config) E.noSample T.empty rate now 0 Nothing [] False Nothing Nothing Known Scheduled

-- No physical service guarantee. Nominal UART rate informs retry/pacing only;
-- delivery windows are refused before issuing work, and submission cannot
-- create a wire-completion RTT sample.
startBuffered :: R.Limits -> W.Sequence -> X.BitRate -> E.Config -> C.Instant C.Host -> Session link device a
startBuffered limits sequence' rate config now = (start limits sequence' rate config now) {serviceContract=Buffered}

-- The seed is a probe sequence, not knowledge of the peer. Empty frames execute
-- no commands; both an ACK and a NAK report the peer's next expected sequence.
-- Requires exclusive ownership and a fresh ordered receive stream, as does the
-- established ledger. Wire sequence bits cannot certify connection freshness.
discover :: R.Limits -> W.Sequence -> X.BitRate -> E.Config -> C.Instant C.Host -> Session link device a
discover limits seed rate config now = (start limits seed rate config now) {sequenceState=Seeking limits seed Nothing}

discoverBuffered :: R.Limits -> W.Sequence -> X.BitRate -> E.Config -> C.Instant C.Host -> Session link device a
discoverBuffered limits seed rate config now = (discover limits seed rate config now) {serviceContract=Buffered}

sequenceKnown :: Session link device a -> Bool
sequenceKnown state = case sequenceState state of Known -> True; Seeking {} -> False

-- Results are explicit per operation. Binding a later failed operation retains
-- earlier attempted effects; this is not a transaction over physical writes.
newtype Control link device a result = Control (State.State (Session link device a) result)
    deriving newtype (Functor, Applicative, Monad)
run :: Session link device a -> Control link device a result -> (result,Session link device a)
run state (Control computation) = State.runState computation state

pending :: Session link device a -> [(R.Ticket link,a)]
pending = map (\e -> (R.ticket e,value (R.value e))) . R.pending . ledgerState
-- Includes accepted data still awaiting notification eligibility.
reservedBytes :: Session link device a -> Int
reservedBytes = R.reservedBytes . ledgerState
estimate :: Session link device a -> E.Estimate
estimate = timingState
stopped :: Session link device a -> Maybe (Problem link)
stopped = halted

-- An ACK can precede the driver's write-completion callback. The ledger being
-- empty therefore does not imply that another write may begin.
activeOutput :: Session link device a -> Maybe (Output link)
activeOutput = fmap fst . activeWrite

nextWake :: Session link device a -> Maybe (Wake link)
nextWake state | Just _ <- halted state = Nothing
              | Just _ <- activeWrite state = Nothing
              | Part scheduled _ _ _ _: _ <- queued state = Just (WriteWake (max scheduled (observedTime state)))
              | Seeking _ _ deadline <- sequenceState state = Just (ProbeWake (maybe (observedTime state) (max (observedTime state)) deadline))
              | otherwise = fmap (\token -> RetryWake (maximum [observedTime state,T.wakeAt token,
                    maybe (T.wakeAt token) id (deferredRetry state)]) token) (T.armed (retryState state))

at :: C.Instant C.Host -> (Session link device a -> (Either (Problem link) result,Session link device a))
    -> Control link device a (Either (Problem link) result)
at now transition = Control $ State.state $ \state ->
    if now < observedTime state then (Left (ClockRegressed (observedTime state) now),state)
    else transition state {observedTime=now}

-- Observe time without emitting or retiring transport work. Connection-level
-- deadlines can then stop publication before a due link retry is serviced.
advance :: C.Instant C.Host -> Control link device a (Either (Problem link) ())
advance now = at now (\state -> (Right (),state))

available :: Session link device a -> Maybe (Either (Problem link) (Decision link))
available state | Just _ <- halted state = Just (Left OutputSuspended)
                | Just _ <- activeWrite state = Just (Right AwaitCompletion)
                | Part time _ _ _ _: _ <- queued state = Just (Right (WaitUntil (max time (observedTime state))))
                | otherwise = Nothing

admissible :: C.Instant C.Host -> Part link device a -> Either D.Conflict (C.Instant C.Host)
admissible now (Part planned _ _ entries _) = do
    opportunity <- foldM restrict Nothing [D.shift (scale (-1) offset) w | (e,offset) <- entries, w <- windows (R.value e)]
    pure (maybe ready D.earliest opportunity)
  where
    ready = max now planned
    restrict previous window = do
        combined <- maybe (Right window) (`D.intersect` window) previous
        Just <$> D.notBefore ready combined

emit :: C.Instant C.Host -> Part link device a -> Session link device a
    -> (Either (Problem link) (Decision link),Session link device a)
emit now part@(Part _ payload duration _ _) state =
    let output = Output (WriteId (nextIdentifier state)) payload now (C.after duration now) (serviceContract state)
    in (Right (Emit output),state {activeWrite=Just (output,part),nextIdentifier=nextIdentifier state+1,deferredRetry=Nothing})

suspend :: Problem link -> Session link device a -> (Either (Problem link) result,Session link device a)
suspend problem state = (Left problem,state {halted=Just problem,queued=[],retryState=T.cancel (retryState state),deferredRetry=Nothing})

send :: C.Instant C.Host -> W.Payload -> [D.Window device] -> a -> Control link device a (Either (Problem link) (Decision link))
send now body bounds metadata = at now $ \state -> case available state of
    Just result -> (result,state)
    Nothing | not (sequenceKnown state) -> (Left SequenceUnknown,state)
    Nothing | serviceContract state == Buffered && not (null bounds) -> (Left UnverifiedTiming,state)
    Nothing | needsSync state && not (null (R.pending (ledgerState state))) -> (Left RecoveryRequired,state)
    Nothing -> case R.issue body (Item metadata bounds) (ledgerState state) of
        Left problem -> (Left (Credit problem),state)
        Right (entry,nextLedger) ->
            let prefix = if needsSync state then B.singleton 126 else B.empty
                offset = X.serviceDuration (X.uart8N1Bytes (bitRate state) prefix)
                payload = prefix <> R.encoded entry
                duration = X.serviceDuration (X.uart8N1Bytes (bitRate state) payload)
                part = Part now payload duration [(entry,offset)] True
            in case admissible now part of
                Left conflict -> (Left (Timing conflict),state)
                Right ready | ready > now -> (Right (WaitUntil ready),state)
                Right _ ->
                    let timer = if null (R.pending (ledgerState state))
                            then T.arm (C.after (add duration (E.timeout (timingState state))) now) (retryState state)
                            else retryState state
                    in emit now part state {ledgerState=nextLedger,retryState=timer}

retry :: C.Instant C.Host -> T.Alarm link -> P.Mode -> Control link device a (Either (Problem link) (Decision link))
retry now token mode = at now $ \state -> case available state of
    Just result -> (result,state)
    Nothing -> case T.due now token (retryState state) of
        Nothing -> (Right NoOutput,state)
        Just cause -> case P.plan mode (bitRate state) now windows (ledgerState state) of
            Left conflict -> suspend (ReplayTiming conflict) state
            Right Nothing -> (Right NoOutput,state {retryState=T.cancel (retryState state),deferredRetry=Nothing})
            Right (Just planned) | P.syncAt planned > now -> (Right (WaitUntil (P.syncAt planned)),state {deferredRetry=Just (P.syncAt planned)})
            Right (Just planned) ->
                let estimate' = case cause of T.Timeout -> E.backoff (timingState state); T.NegativeAcknowledgement -> timingState state
                    deadline = C.after (E.timeout estimate') (P.finishedAt planned)
                    frames = NE.toList (P.attempts planned)
                    make time payload es = Part time payload (X.serviceDuration (X.uart8N1Bytes (bitRate state) payload)) es False
                    firstPart :| rest = case mode of
                        P.Contiguous -> let (_,payload) = NE.head (P.writes planned) in
                            make now payload [(P.entry f,C.elapsed (P.startsAt f) now) | f <- frames] :| []
                        P.Paced -> make now (B.singleton 126) [] :|
                            [make (P.startsAt f) (R.encoded (P.entry f)) [(P.entry f,seconds 0)] | f <- frames]
                in case T.attempted now token deadline (ledgerState state) (retryState state) of
                    Left problem -> (Left (RetryRejected problem),state)
                    Right (_,timer) -> emit now firstPart state {queued=rest,retryState=timer,timingState=estimate',samplingState=E.replayed (samplingState state)}

continue :: C.Instant C.Host -> Control link device a (Either (Problem link) (Decision link))
continue now = at now $ \state -> case (halted state,activeWrite state,queued state) of
    (Just _,_,_) -> (Left OutputSuspended,state)
    (_,Just _,_) -> (Right AwaitCompletion,state)
    (_,_,[]) -> (Right NoOutput,state)
    (_,_,part:rest) -> case admissible now part of
        Left conflict -> suspend (Timing conflict) state
        Right ready | ready > now -> (Right (WaitUntil ready),state)
        Right _ -> emit now part state {queued=rest}

-- Service existing obligations before considering new originals. nextWake
-- already gives queued replay parts priority over the retry alarm and suppresses
-- both while a driver write is active. Use its effective deadline, including
-- replay deferral, rather than the raw alarm's earlier deadline.
-- NoOutput means no existing work is ready now; future nextWake remains live.
service :: C.Instant C.Host -> P.Mode -> Control link device a (Either (Problem link) (Decision link))
service now mode = do
    state <- Control State.get
    case nextWake state of
        Just (ProbeWake deadline) | deadline <= now -> sendProbe now
        Just (RetryWake deadline token) | deadline <= now -> retry now token mode
        _ -> continue now

-- A probe is a physical write but owns no application ledger entry. Repeating
-- the same empty frame after a lost response is harmless even when the first
-- probe matched and advanced the peer. Framing padding permits resynchronization.
sendProbe :: C.Instant C.Host -> Control link device a (Either (Problem link) (Decision link))
sendProbe now = at now $ \state -> case (available state,sequenceState state) of
    (Just result,_) -> (result,state)
    (Nothing,Known) -> (Right NoOutput,state)
    (Nothing,Seeking limits seed previous) ->
        let timing = maybe (timingState state) (const (E.backoff (timingState state))) previous
            payload = B.singleton 126 <> W.encodeFrame (W.frame seed W.emptyPayload)
            duration = X.serviceDuration (X.uart8N1Bytes (bitRate state) payload)
            deadline = C.after (add duration (E.timeout timing)) now
            part = Part now payload duration [] False
        in emit now part state {sequenceState=Seeking limits seed (Just deadline),timingState=timing}

complete :: C.Instant C.Host -> WriteId link -> Completion -> Control link device a (Either (Problem link) ())
complete now token outcome = at now $ \state -> case activeWrite state of
    Nothing -> (Left StaleCompletion,state)
    Just (output,Part _ _ _ entries original)
        | identifier output /= token -> (Left StaleCompletion,state)
        | outcome == Submitted && serviceContract state /= Buffered || outcome == Written && serviceContract state /= Scheduled ->
            (Left CompletionMismatch,state)
        | outcome == Written && now < finishes output -> (Left (CompletionTooEarly (finishes output)),state)
        | otherwise ->
            let remaining = R.pending (ledgerState state)
                member e = any ((== R.ticket e) . R.ticket) remaining
                sample = case (outcome,original,entries) of
                    (Written,True,[(entry,_)]) | member entry -> E.transmitted entry (finishes output) (samplingState state)
                    (Submitted,_,_) -> E.noSample
                    (Failed,_,_) -> E.replayed (samplingState state)
                    _ -> samplingState state
                discovery = case sequenceState state of
                    Seeking limits seed _ -> Seeking limits seed (Just (C.after (E.timeout (timingState state))
                        (if outcome==Written then finishes output else now)))
                    Known -> Known
                clear = state {activeWrite=Nothing,samplingState=sample,needsSync=outcome==Failed,sequenceState=discovery,
                    queued=if outcome==Failed then [] else queued state,deferredRetry=Nothing}
                headCompleted = case (remaining,entries) of
                    (headEntry:_,[(entry,_)]) -> R.ticket headEntry == R.ticket entry
                    _ -> False
                extend = outcome==Failed || original && headCompleted || not original && null (queued clear)
                deadline = C.after (E.timeout (timingState state)) (if outcome==Written then finishes output else now)
                timer | null remaining || isJust (halted state) = T.cancel (retryState state)
                      | outcome==Failed = T.arm deadline (retryState state)
                      | extend && maybe True ((== T.Timeout) . T.reason) (T.armed (retryState state)) =
                          T.arm (maybe deadline (max deadline . T.wakeAt) (T.armed (retryState state))) (retryState state)
                      | otherwise = retryState state
            in (Right (),clear {retryState=timer})

receive :: C.Instant C.Host -> ByteString -> Control link device a (Either (Problem link) [Notice link a])
receive now bytes' = at now $ \state ->
    let (events,decoder) = S.feed bytes' (decoderState state)
        (updated,notices) = foldl' observe (state {decoderState=decoder},Q.empty) events
    in (Right (toList notices),updated)
  where
    observe (initial,out) event = case event of
        S.Received offset frame ->
          let (state,out') = case sequenceState initial of
                Known -> (initial,out)
                Seeking limits _ _ ->
                    (initial {ledgerState=R.start limits (W.frameSequence frame),sequenceState=Known},
                        out Q.|> SequenceEstablished (W.frameSequence frame))
          in case R.receive frame (ledgerState state) of
            Left problem -> (state,out' Q.|> InvalidFrame offset problem)
            Right (receipt,ledger) ->
                let (sample,probe,timingNotices) = case E.acknowledged now receipt (samplingState state) of
                        Left problem -> (Nothing,E.noSample,[InvalidTiming problem])
                        Right (observed,remaining) -> (observed,remaining,[])
                    (timing,sampleNotices) = case sample of
                        Nothing -> (timingState state,[])
                        Just duration -> case E.sample duration (timingState state) of
                            Left problem -> (timingState state,[InvalidTiming problem])
                            Right updated -> (updated,[])
                    pending' = R.pending ledger
                    stillNeeded (Part _ _ _ entries _) = null entries || any (\(e,_) -> any ((== R.ticket e) . R.ticket) pending') entries
                    queue = filter stillNeeded (queued state)
                    changed = not (null (R.accepted receipt))
                    timer | Just _ <- halted state = T.cancel (retryState state)
                          | null pending' = T.cancel (retryState state)
                          | changed = case pending' of
                              first:_ -> T.arm (C.after (add (E.timeout timing) (X.serviceDuration (X.uart8N1Bytes (bitRate state) (R.encoded first)))) now) (retryState state)
                              [] -> T.cancel (retryState state)
                          | otherwise = retryState state
                    requested = if isJust (halted state) then timer else T.requestFast now receipt ledger timer
                    reports = [Accepted (R.ticket e) (value (R.value e)) | e <- R.accepted receipt]
                        ++ [NotificationReady (R.ticket e) (value (R.value e)) | e <- R.notificationReady receipt]
                        ++ maybe [] (pure . Response) (R.response receipt) ++ timingNotices ++ sampleNotices
                in (state {ledgerState=ledger,samplingState=if null pending' then E.noSample else probe,
                    timingState=timing,retryState=requested,queued=queue,
                    deferredRetry=if changed || T.armed requested /= T.armed (retryState state) then Nothing else deferredRetry state},out' <> Q.fromList reports)
        _ -> (initial,out Q.|> Framing event)
