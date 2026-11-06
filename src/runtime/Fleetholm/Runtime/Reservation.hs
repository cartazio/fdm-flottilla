{-# LANGUAGE RoleAnnotations #-}
-- Reservations for one finite pool, before allocation reaches the device.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Reservation
    ( State, Ticket, start, available, reservations, nextRelease
    , reserve, processed, advance, Problem (..) ) where

import Data.Map.Strict qualified as Map
import Fleetholm.Clock qualified as C

type role Ticket nominal
newtype Ticket pool = Ticket Integer deriving (Eq,Ord,Show)
data Entry device = InTransit !(C.Tick device) | Processed !(C.Tick device) deriving (Eq,Show)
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
nextRelease (State _ _ _ entries) = case [at | Processed at <- Map.elems entries] of
    [] -> Nothing
    times -> Just (minimum times)

-- Reserve BEFORE publishing an allocating command. Caller contract: after
-- processing at p, this allocation is free no later than max(p,release).
-- The bound must describe actual resource semantics, not merely a planned
-- pulse time. Replay reuses the ticket; it must not reserve a second slot.
reserve :: C.Tick device -> State pool device
    -> Either (Problem pool device) (Ticket pool,State pool device)
reserve release state@(State capacity now next entries)
    | available state == 0 = Left Full
    | otherwise = Right (Ticket next,State capacity now (next+1) (Map.insert next (InTransit release) entries))

-- Evidence that command processing finished, not just OS submission or a
-- transport response that may have been emitted during frame dispatch.
processed :: Ticket pool -> State pool device
    -> Either (Problem pool device) ([Ticket pool],State pool device)
processed ticket@(Ticket key) (State capacity now next entries) = case Map.lookup key entries of
    Nothing -> Left (Unknown ticket)
    Just entry -> let release = case entry of InTransit t -> t; Processed t -> t
                 in if release <= now
                    then Right ([ticket],State capacity now next (Map.delete key entries))
                    else Right ([],State capacity now next (Map.insert key (Processed release) entries))

-- Lower clock evidence can advance independently of processing confirmation.
-- Returned tickets identify retired obligations; failure leaves state intact.
advance :: C.Tick device -> State pool device
    -> Either (Problem pool device) ([Ticket pool],State pool device)
advance now (State capacity before next entries)
    | now < before = Left (ClockRegressed before now)
    | otherwise = let (released,retained) = Map.partition ready entries
                  in Right (map Ticket (Map.keys released),State capacity now next retained)
  where
    ready (InTransit _) = False
    ready (Processed release) = release <= now
