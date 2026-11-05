{-# LANGUAGE RoleAnnotations #-}
-- Retry alarms and duplicate-NAK suppression. Author: Carter Schonwald
module Fleetholm.Runtime.Retry
    ( Cause (..), Alarm, wakeAt, reason, State, empty, armed, arm, cancel
    , requestFast, due, Problem (..), attempted
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Reliable qualified as R

data Cause = Timeout | NegativeAcknowledgement deriving (Eq, Show)
type role Alarm nominal
data Alarm link = Alarm !Integer !(C.Instant C.Host) !Cause deriving (Eq, Show)
wakeAt :: Alarm link -> C.Instant C.Host
wakeAt (Alarm _ t _) = t
reason :: Alarm link -> Cause
reason (Alarm _ _ cause) = cause

-- Generations identify wakeups within one serially owned connection lifetime.
-- Ticket coordinates, unlike wire sequence bits, retain order across wraps.
type role State nominal
data State link = State !Integer !(Maybe (Alarm link)) !(Maybe (R.Ticket link))
    !(Maybe (R.Ticket link)) deriving (Eq, Show)

empty :: State link
empty = State 0 Nothing Nothing Nothing
armed :: State link -> Maybe (Alarm link)
armed (State _ alarm _ _) = alarm

schedule :: Cause -> C.Instant C.Host -> State link -> State link
schedule cause at (State generation _ ignored replayedThrough) =
    State (generation+1) (Just (Alarm generation at cause)) ignored replayedThrough

-- The owner computes timeout deadlines from its send/progress policy. Replacing
-- an alarm, even at the same time, invalidates the old callback token.
arm :: C.Instant C.Host -> State link -> State link
arm = schedule Timeout
cancel :: State link -> State link
cancel (State generation _ ignored replayedThrough) = State generation Nothing ignored replayedThrough

-- Call after receiving this receipt and adopting its corresponding ledger.
-- An already scheduled fast retry coalesces further NAKs without token churn.
requestFast :: C.Instant C.Host -> R.Receipt link a -> R.State link a -> State link -> State link
requestFast now receipt ledger state@(State _ current ignored _)
    | not (R.retrySuggested receipt) || null (R.pending ledger) = state
    | maybe False (R.nextUnaccepted ledger <=) ignored = state
    | maybe False ((== NegativeAcknowledgement) . reason) current = state
    | otherwise = schedule NegativeAcknowledgement now state

-- Inspection grants no authority to write. Timer backends may deliver cancelled
-- callbacks; both token identity and the absolute deadline must still match.
due :: C.Instant C.Host -> Alarm link -> State link -> Maybe Cause
due now token state
    | armed state == Just token && now >= wakeAt token = Just (reason token)
    | otherwise = Nothing

data Problem = StaleAlarm | BeforeDeadline !(C.Instant C.Host)
    | NoPendingFrames | NextWakeNotAfterAttempt deriving (Eq, Show)

-- Commit only AFTER replay admission and immediately BEFORE attempting output.
-- A failed/partial write is still an attempt. The owner must invalidate RTT
-- sampling and account for any queued output; this function performs no I/O.
-- nextWake is explicit: paced batches may need a different rearm policy from
-- native contiguous replay's first-frame completion plus RTO.
attempted :: C.Instant C.Host -> Alarm link -> C.Instant C.Host -> R.State link a
    -> State link -> Either Problem (Cause,State link)
attempted now token nextWake ledger state@(State generation _ _ previousReplay)
    | armed state /= Just token = Left StaleAlarm
    | now < wakeAt token = Left (BeforeDeadline (wakeAt token))
    | null (R.pending ledger) = Left NoPendingFrames
    | nextWake <= now = Left NextWakeNotAfterAttempt
    | otherwise = Right (cause,schedule Timeout nextWake updated)
  where
    cause = reason token
    seen = R.nextUnaccepted ledger
    issued = R.nextIssue ledger
    ignoreThrough = case cause of
        Timeout -> issued
        NegativeAcknowledgement -> maybe seen (max seen) previousReplay
    updated = State generation Nothing (Just ignoreThrough) (Just issued)
