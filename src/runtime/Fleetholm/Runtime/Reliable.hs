{-# LANGUAGE RoleAnnotations #-}
-- Established-link frame ledger. Author: Carter Schonwald
module Fleetholm.Runtime.Reliable
    ( Limits, limits, LimitProblem (..), Ticket, ticketNumber
    , Entry, ticket, frame, encoded, value, State, start, issue, IssueProblem (..)
    , nextUnaccepted, nextNotification, nextIssue, pending, awaitingNotification, reservedBytes
    , Receipt, accepted, notificationReady, response, Acknowledgement (..), acknowledgement, retrySuggested
    , ReceiveProblem (..), receive, replayBytes
    ) where

import Fleetholm.Backend.Klipper.Wire qualified as W
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Q

data Limits = Limits !Int !Int deriving (Eq, Show)
data LimitProblem = FrameLimitOutsideRange | ByteLimitBelowMinimumFrame deriving (Eq, Show)

limits :: Int -> Int -> Either (NonEmpty LimitProblem) Limits
limits frames bytes = case [FrameLimitOutsideRange | frames < 1 || frames > 15]
    ++ [ByteLimitBelowMinimumFrame | bytes < 5] of
    [] -> Right (Limits frames bytes)
    p:ps -> Left (p :| ps)

type role Ticket nominal
newtype Ticket link = Ticket Integer deriving (Eq, Ord, Show)
ticketNumber :: Ticket link -> Integer
ticketNumber (Ticket n) = n

type role Entry nominal representational
data Entry link a = Entry !(Ticket link) !W.Frame !ByteString a deriving (Eq, Show)
ticket :: Entry link a -> Ticket link
ticket (Entry t _ _ _) = t
frame :: Entry link a -> W.Frame
frame (Entry _ f _ _) = f
encoded :: Entry link a -> ByteString
encoded (Entry _ _ bytes _) = bytes
value :: Entry link a -> a
value (Entry _ _ _ a) = a

-- Queue covers [notification, issue); unaccepted entries are its suffix.
-- A data response may leave exactly one accepted entry awaiting notification.
type role State nominal representational
data State link a = State !Limits !Integer !W.Sequence !Integer !Integer
    !(Seq (Entry link a)) !(Maybe Integer) deriving (Eq, Show)

-- Start only after establishing the peer's next expected sequence. This is not
-- discovery, bootstrap resynchronization, or proof of a fresh connection epoch.
start :: Limits -> W.Sequence -> State link a
start capacity sequence' = State capacity n sequence' n n Q.empty Nothing
  where n = toInteger (W.sequenceValue sequence')

nextIssue, nextUnaccepted, nextNotification :: State link a -> Ticket link
nextIssue (State _ n _ _ _ _ _) = Ticket n
nextUnaccepted (State _ _ _ n _ _ _) = Ticket n
nextNotification (State _ _ _ _ n _ _) = Ticket n

pending :: State link a -> [Entry link a]
pending (State _ _ _ seen notified entries _) = toList (Q.drop (fromInteger (seen-notified)) entries)

awaitingNotification :: State link a -> [Entry link a]
awaitingNotification (State _ _ _ seen notified entries _) = toList (Q.take (fromInteger (seen-notified)) entries)

entryBytes :: Entry link a -> Int
entryBytes = B.length . encoded

-- Includes the most recent data-accepted frame until notification eligibility.
reservedBytes :: State link a -> Int
reservedBytes (State _ _ _ _ _ entries _) = sum (fmap entryBytes entries)

data IssueProblem = OutstandingFrameLimit | OutstandingByteLimit !Int !Int deriving (Eq, Show)

-- Issue allocates identity and retains immutable frame bytes for the transport.
-- It does not perform an OS write. A write failure leaves this replay obligation.
issue :: W.Payload -> a -> State link a -> Either (NonEmpty IssueProblem) (Entry link a,State link a)
issue payload metadata state@(State capacity@(Limits maxFrames maxBytes) next sequence' seen notified entries lastEmpty) =
    case [OutstandingFrameLimit | next-seen >= fromIntegral maxFrames]
        ++ [OutstandingByteLimit needed maxBytes | needed > maxBytes] of
        p:ps -> Left (p :| ps)
        [] -> Right (entry,State capacity (next+1) (W.nextSequence sequence') seen notified (entries |> entry) lastEmpty)
  where
    outgoing = W.frame sequence' payload
    entry = Entry (Ticket next) outgoing (W.encodeFrame outgoing) metadata
    needed = reservedBytes state + entryBytes entry

data Acknowledgement = ResponseData | NewEmptyAcknowledgement | RepeatedEmptyAcknowledgement deriving (Eq, Show)
type role Receipt nominal representational
data Receipt link a = Receipt ![Entry link a] ![Entry link a] !(Maybe W.Payload) !Acknowledgement !Bool deriving (Eq, Show)

accepted, notificationReady :: Receipt link a -> [Entry link a]
accepted (Receipt entries _ _ _ _) = entries
notificationReady (Receipt _ entries _ _ _) = entries
response :: Receipt link a -> Maybe W.Payload
response (Receipt _ _ payload _ _) = payload
acknowledgement :: Receipt link a -> Acknowledgement
acknowledgement (Receipt _ _ _ kind _) = kind
retrySuggested :: Receipt link a -> Bool
retrySuggested (Receipt _ _ _ _ suggested) = suggested

data ReceiveProblem = OutsideSentWindow
    { observedSequence :: !W.Sequence, firstPossible :: !Integer, lastPossible :: !Integer
    } deriving (Eq, Show)

-- Input framing/CRC is already checked by Wire. Lift into [seen,next], whose
-- width is <16. This uniqueness is conditional on a fresh ordered receive stream:
-- the four wire bits cannot disambiguate arbitrarily stale frames after reuse.
-- Response sequence numbers describe HOST progress, not response identities.
receive :: W.Frame -> State link a -> Either ReceiveProblem (Receipt link a,State link a)
receive incoming (State capacity next sequence' seen notified entries lastEmpty)
    | lifted > next = Left (OutsideSentWindow observed seen next)
    | otherwise = Right (receipt,updated)
  where
    observed = W.frameSequence incoming
    lifted = seen + (toInteger (W.sequenceValue observed)-seen) `mod` 16
    body = W.framePayload incoming
    isData = not (B.null (W.payloadBytes body))
    notifyThrough = max notified (if isData then lifted-1 else lifted)
    newlySeen = toList (Q.take (fromInteger (lifted-seen)) (Q.drop (fromInteger (seen-notified)) entries))
    (newlyReady,remaining) = Q.splitAt (fromInteger (notifyThrough-notified)) entries
    kind | isData = ResponseData
         | lastEmpty == Just lifted = RepeatedEmptyAcknowledgement
         | otherwise = NewEmptyAcknowledgement
    updated = State capacity next sequence' lifted notifyThrough remaining (if isData then lastEmpty else Just lifted)
    receipt = Receipt newlySeen (toList newlyReady) (if isData then Just body else Nothing) kind
        (kind == RepeatedEmptyAcknowledgement && lifted < next)

-- Go-back-N replay of unaccepted frames, byte-identical and in issue order.
-- The leading sync byte is framing recovery, not a newly sequenced command.
-- Retry timing, duplicate-NAK suppression and RTT sampling are separate policies.
replayBytes :: State link a -> Maybe ByteString
replayBytes state = case pending state of
    [] -> Nothing
    entries -> Just (B.singleton 126 <> B.concat (map encoded entries))
