{-# LANGUAGE RoleAnnotations #-}
-- Nonempty counted availability multiset. Author: Carter Schonwald
module Fleetholm.Runtime.Internal.SlotPool (Pool, pool, availability, nextAvailable, replaceEarliest) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as M

type role Pool nominal
data Pool time = Pool !time !Int !(M.Map time Int) deriving (Eq, Show)

pool :: Ord time => NonEmpty time -> Pool time
pool (t :| ts) = foldl' (flip insert) (Pool t 1 M.empty) ts

insert :: Ord time => time -> Pool time -> Pool time
insert t (Pool first count rest)
    | t < first = Pool t 1 (M.insert first count rest)
    | t == first = Pool first (count+1) rest
    | otherwise = Pool first count (M.insertWith (+) t 1 rest)

replaceEarliest :: Ord time => time -> Pool time -> Pool time
replaceEarliest t (Pool first count rest)
    | count > 1 = insert t (Pool first (count-1) rest)
    | otherwise = case M.minViewWithKey rest of
        Nothing -> Pool t 1 M.empty
        Just ((next,n),remaining) -> insert t (Pool next n remaining)

nextAvailable :: Pool time -> time
nextAvailable (Pool first _ _) = first

availability :: Pool time -> [(time,Int)]
availability (Pool first count rest) = (first,count) : M.toAscList rest
