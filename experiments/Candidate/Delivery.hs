{-# LANGUAGE RoleAnnotations #-}
-- Fixed-order admission to a finite device buffer. Author: Carter Schonwald
module Candidate.Delivery
    ( Window, window, earliest, latest, intersect, Horizon, horizon, beforeTarget, Problem (..)
    , Occupancy (..), Job, job, requested, occupancy, payload
    , Pool, pool, availability, State, start, previousArrival, remainingPool
    , Admission, admittedJob, arrivesAt, slotAvailableAt
    , Conflict (..), admit, plan
    ) where

import Candidate.Clock qualified as C
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as M

type role Window nominal
data Window device = Window !(C.Tick device) !(C.Tick device) deriving (Eq, Show)

data Problem = ReversedWindow | DisjointWindows | InvalidHorizon deriving (Eq, Show)

window :: C.Tick device -> C.Tick device -> Either Problem (Window device)
window lo hi | lo <= hi = Right (Window lo hi)
             | otherwise = Left ReversedWindow

earliest, latest :: Window device -> C.Tick device
earliest (Window lo _) = lo
latest (Window _ hi) = hi

intersect :: Window device -> Window device -> Either Problem (Window device)
intersect a b | lo <= hi = Right (Window lo hi)
              | otherwise = Left DisjointWindows
  where lo = max (earliest a) (earliest b)
        hi = min (latest a) (latest b)

type role Horizon nominal
newtype Horizon device = Horizon Integer deriving (Eq, Show)

-- Strictly below the half-period ambiguity of a 32-bit counter. This bounds
-- integer comparisons only; it is not a latency or clock-estimation guarantee.
horizon :: Integer -> Either Problem (Horizon device)
horizon n | n > 0 && n < 2147483648 = Right (Horizon n)
          | otherwise = Left InvalidHorizon

beforeTarget :: Horizon device -> C.Tick device -> Window device
beforeTarget (Horizon n) target = Window (C.tick (C.tickCount target-n)) target

-- A slot is acquired on arrival and released at max(arrival, declared tick).
-- Even an immediately released allocation requires one slot at acquisition.
-- The caller must establish this release bound from the command semantics;
-- it is not inferred from a last pulse or a transport acknowledgement.
data Occupancy device = NoSlot | SlotUntil !(C.Tick device) deriving (Eq, Show)

type role Job nominal representational
data Job device a = Job !(Window device) !(Occupancy device) a deriving (Eq, Show)

job :: Window device -> Occupancy device -> a -> Job device a
job = Job

requested :: Job device a -> Window device
requested (Job w _ _) = w
occupancy :: Job device a -> Occupancy device
occupancy (Job _ o _) = o
payload :: Job device a -> a
payload (Job _ _ a) = a

-- A nonempty counted multiset of slot availability times; equal times need
-- one map entry. No sentinel clock value doubles as a resource-use flag.
type role Pool nominal
data Pool device = Pool !(C.Tick device) !Int !(M.Map (C.Tick device) Int) deriving (Eq, Show)

pool :: NonEmpty (C.Tick device) -> Pool device
pool (t :| ts) = foldl' (flip insertSlot) (Pool t 1 M.empty) ts

insertSlot :: C.Tick device -> Pool device -> Pool device
insertSlot t (Pool first count rest)
    | t < first = Pool t 1 (M.insert first count rest)
    | t == first = Pool first (count+1) rest
    | otherwise = Pool first count (M.insertWith (+) t 1 rest)

replaceFirst :: C.Tick device -> Pool device -> Pool device
replaceFirst t (Pool first count rest)
    | count > 1 = insertSlot t (Pool first (count-1) rest)
    | otherwise = case M.minViewWithKey rest of
        Nothing -> Pool t 1 M.empty
        Just ((next,n),remaining) -> insertSlot t (Pool next n remaining)

availability :: Pool device -> [(C.Tick device,Int)]
availability (Pool first count rest) = (first,count) : M.toAscList rest

type role State nominal
data State device = State !(C.Tick device) !(Pool device) deriving (Eq, Show)

start :: C.Tick device -> Pool device -> State device
start = State
previousArrival :: State device -> C.Tick device
previousArrival (State t _) = t
remainingPool :: State device -> Pool device
remainingPool (State _ p) = p

type role Admission nominal representational
data Admission device a = Admission !(Job device a) !(C.Tick device) !(Maybe (C.Tick device)) deriving (Eq, Show)

admittedJob :: Admission device a -> Job device a
admittedJob (Admission j _ _) = j
arrivesAt :: Admission device a -> C.Tick device
arrivesAt (Admission _ t _) = t
slotAvailableAt :: Admission device a -> Maybe (C.Tick device)
slotAvailableAt (Admission _ _ t) = t

data Conflict device = Conflict
    { requiredArrival :: !(C.Tick device), permittedArrival :: !(C.Tick device)
    , precedingArrival :: !(C.Tick device), slotBound :: !(Maybe (C.Tick device))
    } deriving (Eq, Show)

-- Earliest arrival for the declared order. The previous arrival supplies an
-- order constraint; slot selection is independent of command priority.
-- Failure leaves the caller's immutable state unchanged. These chosen arrival
-- times are a plan, not independent jitter allowances or evidence of delivery.
admit :: State device -> Job device a -> Either (Conflict device) (Admission device a,State device)
admit (State previous oldPool@(Pool first _ _)) j
    | arrival > latest (requested j) = Left (Conflict arrival (latest (requested j)) previous free)
    | otherwise = Right (Admission j arrival free,State arrival updated)
  where
    free = case occupancy j of NoSlot -> Nothing; SlotUntil _ -> Just first
    arrival = maximum (previous : earliest (requested j) : maybe [] pure free)
    updated = case occupancy j of
        SlotUntil release -> replaceFirst (max arrival release) oldPool
        NoSlot -> oldPool

-- Dependent failures stop at the first infeasible command. Index is zero-based.
-- Returned state is available only if the whole batch is admitted.
plan :: State device -> [Job device a] -> Either (Int,Conflict device) ([Admission device a],State device)
plan = go 0 []
  where
    go _ out state [] = Right (reverse out,state)
    go index out state (j:js) = case admit state j of
        Left failure -> Left (index,failure)
        Right (a,next) -> go (index+1) (a:out) next js
