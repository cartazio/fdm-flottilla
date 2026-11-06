{-# LANGUAGE RoleAnnotations #-}
-- Reservations for one finite pool, before allocation reaches the device.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Reservation
    ( State, Ticket, start, available, reservations, nextRelease
    , Release (..), reserve, processed, released, advance, Problem (..) ) where

import Data.Map.Strict qualified as Map
import Fleetholm.Clock qualified as C

type role Ticket nominal
newtype Ticket pool = Ticket Integer deriving (Eq,Ord,Show)
-- ByTime is a caller-proved bound, not a nominal schedule coordinate.
-- ByObservation waits for explicit release evidence; no timer can supply it.
data Release device = ByTime !(C.Tick device) | ByObservation deriving (Eq,Show)

-- A released allocation can still owe its dispatch-completion notification.
-- Keeping that obligation avoids turning its later notification into an unknown
-- ticket. An entry with both facts is retired rather than stored.
data Entry device = InTransit !(Release device) | Processed !(Release device) | ReleaseObserved
    deriving (Eq,Show)
type role State nominal nominal
data State pool device = State !Int !(C.Tick device) !Integer !(Map.Map Integer (Entry device))
    deriving (Eq,Show)
data Problem pool device = InvalidCapacity !Int | Full | Unknown !(Ticket pool)
    | ClockRegressed !(C.Tick device) !(C.Tick device) deriving (Eq,Show)

-- One state lineage per pool lifetime; tickets must not cross lineages/epochs.
-- The initial pool is empty. Observed time is a lower bound on device time.
start :: Int -> C.Tick device -> Either (Problem pool device) (State pool device)
start capacity now
    | capacity <= 0 = Left (InvalidCapacity capacity)
    | otherwise = Right (State capacity now 0 Map.empty)

available :: State pool device -> Int
available (State capacity _ _ entries) = capacity - Map.size entries
reservations :: State pool device -> [Ticket pool]
reservations (State _ _ _ entries) = map Ticket (Map.keys entries)

-- Only confirmed allocations have a time-based wake. In-transit work needs
-- processing evidence even if its release bound has already passed.
nextRelease :: State pool device -> Maybe (C.Tick device)
nextRelease (State _ _ _ entries) = case [at | Processed (ByTime at) <- Map.elems entries] of
    [] -> Nothing
    times -> Just (minimum times)

-- Reserve BEFORE publishing an allocating command. For ByTime release, after
-- processing at p the allocation must be free no later than max(p,release).
-- For ByObservation, retain the ticket until a release witness is available.
-- Replay reuses the ticket; it must not reserve a second slot.
reserve :: Release device -> State pool device
    -> Either (Problem pool device) (Ticket pool,State pool device)
reserve release state@(State capacity now next entries)
    | available state == 0 = Left Full
    | otherwise = Right (Ticket next,State capacity now (next+1) (Map.insert next (InTransit release) entries))

-- Evidence that command processing finished, not just OS submission or a
-- transport response that may have been emitted during frame dispatch.
processed :: Ticket pool -> State pool device
    -> Either (Problem pool device) ([Ticket pool],State pool device)
processed ticket = change ticket $ \now -> \case
    ReleaseObserved -> Nothing
    InTransit condition -> confirm now condition
    Processed condition -> confirm now condition
  where
    confirm now (ByTime at) | at <= now = Nothing
    confirm _ condition = Just (Processed condition)

-- Evidence that THIS original allocation has occurred and is already free.
-- A prediction, free slot observed before allocation, or unrelated release is
-- insufficient. Evidence may precede processing notification, which is retained
-- as a separate obligation. Repetition is idempotent while the ticket is live;
-- after retirement, stale evidence is Unknown and cannot credit a replacement.
released :: Ticket pool -> State pool device
    -> Either (Problem pool device) ([Ticket pool],State pool device)
released ticket = change ticket $ \_ -> \case
    Processed _ -> Nothing
    _ -> Just ReleaseObserved

change :: Ticket pool -> (C.Tick device -> Entry device -> Maybe (Entry device)) -> State pool device
    -> Either (Problem pool device) ([Ticket pool],State pool device)
change ticket@(Ticket key) update (State capacity now next entries) = case Map.lookup key entries of
    Nothing -> Left (Unknown ticket)
    Just entry -> case update now entry of
        Nothing -> Right ([ticket],State capacity now next (Map.delete key entries))
        Just remaining -> Right ([],State capacity now next (Map.insert key remaining entries))

-- Lower clock evidence can advance independently of processing confirmation.
-- Returned tickets identify retired obligations; failure leaves state intact.
advance :: C.Tick device -> State pool device
    -> Either (Problem pool device) ([Ticket pool],State pool device)
advance now (State capacity before next entries)
    | now < before = Left (ClockRegressed before now)
    | otherwise = let (retired,retained) = Map.partition ready entries
                  in Right (map Ticket (Map.keys retired),State capacity now next retained)
  where
    ready (Processed (ByTime at)) = at <= now
    ready _ = False
