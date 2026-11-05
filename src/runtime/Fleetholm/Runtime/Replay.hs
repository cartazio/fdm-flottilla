{-# LANGUAGE RoleAnnotations #-}
-- Conditional timing plans for original replay bytes. Author: Carter Schonwald
module Fleetholm.Runtime.Replay
    ( Mode (..), Attempt, entry, constraints, startsAt, endsAt
    , Plan, attempts, syncAt, finishedAt, writes, Failure (..), plan
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Dispatch qualified as S
import Fleetholm.Mechanics
import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Runtime.Transmission qualified as T
import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE

data Mode = Contiguous | Paced deriving (Eq, Show)

type role Attempt nominal nominal representational
data Attempt link device a = Attempt !(R.Entry link a) ![S.Window device]
    !(C.Instant C.Host) !(C.Instant C.Host) deriving (Eq, Show)
entry :: Attempt link device a -> R.Entry link a
entry (Attempt e _ _ _) = e
constraints :: Attempt link device a -> [S.Window device]
constraints (Attempt _ windows _ _) = windows
startsAt, endsAt :: Attempt link device a -> C.Instant C.Host
startsAt (Attempt _ _ t _) = t
endsAt (Attempt _ _ _ t) = t

type role Plan nominal nominal representational
data Plan link device a = Plan !Mode !(C.Instant C.Host) !(NonEmpty (Attempt link device a)) deriving (Eq, Show)
attempts :: Plan link device a -> NonEmpty (Attempt link device a)
attempts (Plan _ _ frames) = frames
syncAt :: Plan link device a -> C.Instant C.Host
syncAt (Plan _ t _) = t
finishedAt :: Plan link device a -> C.Instant C.Host
finishedAt = endsAt . NE.last . attempts

-- These are proposed channel start times, not promises made by an OS write.
-- A contiguous plan can be submitted as one byte string; pacing retains gaps.
writes :: Plan link device a -> NonEmpty (C.Instant C.Host,ByteString)
writes (Plan Contiguous t frames) =
    (t,B.singleton 126 <> B.concat (map (R.encoded . entry) (NE.toList frames))) :| []
writes (Plan Paced t frames) = (t,B.singleton 126) :|
    [(startsAt frame,R.encoded (entry frame)) | frame <- NE.toList frames]

-- Conflict coordinates are burst-start times or individual frame-start times,
-- respectively. The ticket identifies the constraint which closed the interval.
type role Failure nominal
data Failure link = BurstConflict !(R.Ticket link) !S.Conflict
    | FrameConflict !(R.Ticket link) !S.Conflict deriving (Eq, Show)

-- All windows constrain initiation of the complete containing frame, including
-- its serialization and downstream delay in the caller's dispatch calculation.
-- [] means no time restriction. The caller owns the validity of those contracts,
-- resource reservations and connection epoch. This never allocates new tickets,
-- changes ledger state, schedules a timer, cancels queued writes or performs I/O.
plan :: Mode -> T.BitRate -> C.Instant C.Host -> (a -> [S.Window device])
    -> R.State link a -> Either (Failure link) (Maybe (Plan link device a))
plan mode rate available timing ledger = case NE.nonEmpty (R.pending ledger) of
    Nothing -> Right Nothing
    Just pending -> Just <$> arrange (fmap describe pending)
  where
    describe e = (e,timing (R.value e),T.serviceDuration (T.uart8N1Bytes rate (R.encoded e)))
    prefix = T.serviceDuration (T.uart8N1Bytes rate (B.singleton 126))
    make start (e,windows,duration) = Attempt e windows start (C.after duration start)
    pick fallback = maybe fallback S.earliest

    arrange frames@(initial :| rest) = case mode of
        Contiguous -> do
            let offsets = withOffsets prefix frames
            opportunity <- foldM (\current (offset,(e,windows,_)) ->
                first (BurstConflict (R.ticket e))
                    (foldM (restrict available) current (map (S.shift (scale (-1) offset)) windows))) Nothing offsets
            let start = pick available opportunity
            pure (Plan mode start (fmap (\(offset,frame) -> make (C.after offset start) frame) offsets))
        Paced -> do
            firstFrame <- schedule (C.after prefix available) initial
            remaining <- go (endsAt firstFrame) rest
            pure (Plan mode available (firstFrame :| remaining))

    schedule ready frame@(e,windows,_) = do
        opportunity <- first (FrameConflict (R.ticket e)) (foldM (restrict ready) Nothing windows)
        pure (make (pick ready opportunity) frame)
    go _ [] = Right []
    go ready (frame:rest) = do
        result <- schedule ready frame
        (result:) <$> go (endsAt result) rest

    withOffsets firstOffset (frame@(_,_,duration) :| rest) =
        (firstOffset,frame) :| more (add firstOffset duration) rest
    more _ [] = []
    more offset (frame@(_,_,duration):rest) = (offset,frame) : more (add offset duration) rest

restrict :: C.Instant C.Host -> Maybe (S.Window device) -> S.Window device
    -> Either S.Conflict (Maybe (S.Window device))
restrict available previous window = do
    combined <- maybe (Right window) (`S.intersect` window) previous
    Just <$> S.notBefore available combined
