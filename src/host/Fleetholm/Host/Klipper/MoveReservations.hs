{-# LANGUAGE RoleAnnotations #-}
-- Compiled run progress connected to the shared Klipper move-record pool.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.MoveReservations
    ( Stream, start, reserve, observe, Problem (..) ) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Sequence (Seq,(|>))
import Data.Sequence qualified as Seq
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.StepProgress qualified as P
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Runtime.Reservation qualified as R

-- One stream per motor/epoch, many streams per shared pool. Pending contains
-- exactly the tickets for runs whose first pulse has not yet been established.
-- A credited ticket can remain in the pool awaiting its processing notification.
type role Stream nominal nominal nominal
data Stream pool actuator device = Stream !(P.Progress actuator device) !(Seq (R.Ticket pool))
    deriving (Eq,Show)

data Problem pool actuator device = Progress !(P.Problem actuator) | Reservation !(R.Problem pool device)
    deriving (Eq,Show)

start :: S.StepIndex actuator -> Stream pool actuator device
start initial = Stream (P.start initial) Seq.empty

-- Reserve and register an ORIGINAL run before publication, in execution order.
-- Its returned ticket belongs in retained command/frame metadata. Replay uses
-- that same ticket and stream; it does not reserve again. A failed publication
-- retains these states for reconciliation rather than silently releasing credit.
reserve :: K.Chunk actuator device source -> Stream pool actuator device -> R.State pool device
    -> Either (R.Problem pool device) (R.Ticket pool,Stream pool actuator device,R.State pool device)
reserve chunk (Stream progress pending) pool = do
    (ticket,next) <- R.reserve R.ByObservation pool
    pure (ticket,Stream (P.append chunk progress) (pending |> ticket),next)

-- The index must come from this motor's ordered counter observations, reconciled
-- to the original index origin. Preserve StepProgress's stream/dispatch/epoch
-- correspondence: no foreign producer, reset, or abandoned suffix treated as
-- execution. This function does not acquire or order the observations itself.
--
-- Klipper frees a run's queued move record before its first pulse. Every newly
-- entered run therefore supplies release evidence for its associated ticket.
-- Returned tickets are actually retired reservations, which may be fewer than
-- the witnessed releases if processing notifications have not yet arrived.
-- Any failure returns no advanced stream or pool; retain both input states.
observe :: S.StepIndex actuator -> Stream pool actuator device -> R.State pool device
    -> Either (Problem pool actuator device) ([R.Ticket pool],Stream pool actuator device,R.State pool device)
observe index (Stream before pending) pool = do
    after <- first Progress (P.observe index before)
    -- Opaque construction keeps one pending ticket per unentered run, so the
    -- nonnegative difference is bounded by Seq.length pending and fits Int.
    let newlyEntered = fromInteger (P.enteredRuns after-P.enteredRuns before)
        (credited,remaining) = Seq.splitAt newlyEntered pending
    (retired,next) <- first Reservation (foldM release ([],pool) credited)
    pure (reverse retired,Stream after remaining,next)
  where
    release (retired,current) ticket = do
        (more,next) <- R.released ticket current
        pure (reverse more ++ retired,next)
