{-# LANGUAGE RoleAnnotations #-}
-- Exact integer feasibility for step-command runs. Author: Carter Schonwald
module Fleetholm.Motion.Compression
    ( Run, run, CommandProblem (..), intervalTicks, pulseCount, incrementTicks, expand, lastTick, countThrough
    , Window, window, lower, upper, ErrorLimit, maxEarlyTicks, earlyWindows, Problem (..)
    , Choice (..), fitPrefix
    , Chunk, anchor, direction, command, requests, timingWindows, compress
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Motion.Steps qualified as S
import Data.List (maximumBy)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)

-- Arithmetic is unbounded while analysing. This command profile requires
-- 1..65535 pulses, signed 16-bit interval increments, and every executed
-- interval in 1..2^31-1 ticks. This is not a wrap/restart scheduling policy.
type role Run nominal
data Run device = Run !Integer !Int !Integer deriving (Eq, Show)
data CommandProblem = CountOutsideRange | IncrementOutsideRange | IntervalOutsideRange deriving (Eq, Show)

maximumInterval :: Integer
maximumInterval = 2147483647

run :: Integer -> Int -> Integer -> Either (NonEmpty CommandProblem) (Run device)
run interval count increment = case faults of
    p:ps -> Left (p :| ps)
    [] -> Right (Run interval count increment)
  where
    finalInterval = interval + fromIntegral (count-1)*increment
    faults = [CountOutsideRange | count < 1 || count > 65535]
        ++ [IncrementOutsideRange | increment < -32768 || increment > 32767]
        ++ [IntervalOutsideRange | interval < 1 || interval > maximumInterval
            || count >= 1 && (finalInterval < 1 || finalInterval > maximumInterval)]

intervalTicks, incrementTicks :: Run device -> Integer
intervalTicks (Run interval _ _) = interval
incrementTicks (Run _ _ increment) = increment

pulseCount :: Run device -> Int
pulseCount (Run _ count _) = count

offset :: Run device -> Int -> Integer
offset (Run interval _ increment) i = n*interval + n*(n-1)*increment `div` 2
  where n = fromIntegral i

expand :: C.Tick device -> Run device -> NonEmpty (C.Tick device)
expand start r = at 1 :| map at [2..pulseCount r]
  where at i = C.tick (C.tickCount start + offset r i)

lastTick :: C.Tick device -> Run device -> C.Tick device
lastTick start r = C.tick (C.tickCount start + offset r (pulseCount r))

-- Rank in the emitted schedule, including a pulse exactly at the queried tick.
-- Validated intervals are positive even when their increment is negative, so
-- offset is strictly increasing on [0,count]. Binary search uses integer
-- arithmetic and at most 16 refinements; no pulse list or square root is needed.
countThrough :: C.Tick device -> Run device -> C.Tick device -> Int
countThrough start r at
    | elapsed < intervalTicks r = 0
    | elapsed >= offset r count = count
    | otherwise = search 0 count
  where
    elapsed = C.tickCount at-C.tickCount start
    count = pulseCount r
    search lo hi
        | lo == hi = lo
        | offset r middle <= elapsed = search middle hi
        | otherwise = search lo (middle-1)
      where middle = (lo+hi+1) `div` 2

type role Window nominal
data Window device = Window !(C.Tick device) !(C.Tick device) deriving (Eq, Show)
type role ErrorLimit nominal
newtype ErrorLimit device = ErrorLimit Integer deriving (Eq, Show)
data Problem device = ReversedWindow !(C.Tick device) !(C.Tick device) | NegativeTolerance
    | NonIncreasingTick !Int !(C.Tick device) !(C.Tick device) | NoFirstInterval !(Window device)
    deriving (Eq, Show)

window :: C.Tick device -> C.Tick device -> Either (Problem device) (Window device)
window lo hi | lo <= hi = Right (Window lo hi)
             | otherwise = Left (ReversedWindow lo hi)

lower, upper :: Window device -> C.Tick device
lower (Window lo _) = lo
upper (Window _ hi) = hi

maxEarlyTicks :: Integer -> Either (Problem device) (ErrorLimit device)
maxEarlyTicks n | n >= 0 = Right (ErrorLimit n)
               | otherwise = Left NegativeTolerance

ordered :: C.Tick device -> [C.Tick device] -> Either (NonEmpty (Problem device)) ()
ordered start ts = case [NonIncreasingTick i a b | (i,a,b) <- zip3 [0..] (start:ts) ts, a >= b] of
    [] -> Right ()
    p:ps -> Left (p :| ps)

-- The inspected host permits early movement only, bounded by both the chosen
-- error and half the preceding requested gap. The first gap uses the actual
-- emitted anchor. This policy is separate from the integer feasibility search.
earlyWindows :: ErrorLimit device -> C.Tick device -> NonEmpty (C.Tick device)
    -> Either (NonEmpty (Problem device)) (NonEmpty (Window device))
earlyWindows tolerance start times = do
    ordered start (NE.toList times)
    pure (boundsFrom tolerance start times)

boundsFrom :: ErrorLimit device -> C.Tick device -> NonEmpty (C.Tick device) -> NonEmpty (Window device)
boundsFrom (ErrorLimit tolerance) start (first :| rest) = bound start first :| zipWith bound (first:rest) rest
  where
    bound a b = Window (C.tick (C.tickCount b - min tolerance ((C.tickCount b-C.tickCount a) `div` 2))) b

data Choice = LatestEnd | SmallestIncrement deriving (Eq, Show)

-- For fixed first interval I, the allowable signed increment A is an integer
-- interval. The frontier enumerates I only in the first pulse's timing window;
-- every later constraint intersects its A interval, with exact floor/ceiling.
data Slice = Slice !Integer !Integer !Integer

ceilDiv :: Integer -> Integer -> Integer
ceilDiv a b = negate ((negate a) `div` b)

fitPrefix :: Choice -> C.Tick device -> NonEmpty (Window device) -> Either (Problem device) (Run device)
fitPrefix choice start (first :| rest) = case NE.nonEmpty initial of
    Nothing -> Left (NoFirstInterval first)
    Just slices -> Right (walk 1 slices rest)
  where
    relative t = C.tickCount t-C.tickCount start
    initial = [Slice i (-32768) 32767 | i <- [max 1 (relative (lower first)) .. min maximumInterval (relative (upper first))]]
    walk n slices remaining
        | n == 65535 = select n slices
        | otherwise = case remaining of
            [] -> select n slices
            next:more -> case NE.nonEmpty (mapMaybe (tighten (n+1) next) (NE.toList slices)) of
                Nothing -> select n slices
                Just narrowed -> walk (n+1) narrowed more
    tighten count bound (Slice i lo hi)
        | lo' <= hi' = Just (Slice i lo' hi')
        | otherwise = Nothing
      where
        n = fromIntegral count
        triangular = n*(n-1) `div` 2
        lo' = maximum [lo,ceilDiv (relative (lower bound)-n*i) triangular,ceilDiv (1-i) (n-1)]
        hi' = minimum [hi,(relative (upper bound)-n*i) `div` triangular,(maximumInterval-i) `div` (n-1)]
    select n slices = maximumBy (comparing score) (fmap candidate slices)
      where
        candidate (Slice i lo hi) = Run i n $ if n == 1 then 0 else case choice of
            LatestEnd -> hi
            SmallestIncrement -> max lo (min hi 0)
        score r = case choice of
            LatestEnd -> (offset r n,intervalTicks r,negate (abs (incrementTicks r)))
            SmallestIncrement -> (negate (abs (incrementTicks r)),offset r n,intervalTicks r)

type role Chunk nominal nominal representational
data Chunk actuator device a = Chunk !(C.Tick device) !S.Direction !(Run device)
    !(NonEmpty (P.Request actuator device a)) !(NonEmpty (Window device))
    deriving (Eq, Show)

anchor :: Chunk actuator device a -> C.Tick device
anchor (Chunk t _ _ _ _) = t

direction :: Chunk actuator device a -> S.Direction
direction (Chunk _ d _ _ _) = d

command :: Chunk actuator device a -> Run device
command (Chunk _ _ r _ _) = r

requests :: Chunk actuator device a -> NonEmpty (P.Request actuator device a)
requests (Chunk _ _ _ ps _) = ps

timingWindows :: Chunk actuator device a -> NonEmpty (Window device)
timingWindows (Chunk _ _ _ _ ws) = ws

-- Greedy longest feasible prefixes, splitting at direction changes and command
-- count limits. This is not a global minimum-command-count claim. Source
-- requests and their timing bounds remain attached to every emitted run.
compress :: Choice -> ErrorLimit device -> C.Tick device -> [P.Request actuator device a]
    -> Either (NonEmpty (Problem device)) [Chunk actuator device a]
compress choice tolerance initial inputs = do
    ordered initial (map P.atTick inputs)
    compile initial inputs
  where
    compile _ [] = Right []
    compile start (first:rest) = do
        let (same,_) = span ((== P.direction first) . P.direction) rest
        -- Inputs were validated once. Every emitted anchor is no later than
        -- its last requested tick, so the next first gap remains positive.
        -- Build bounds lazily, avoiding rescanning the entire remaining suffix.
        let bounds@(w :| ws) = boundsFrom tolerance start (fmap P.atTick (first :| same))
        r <- either (Left . (:| [])) Right (fitPrefix choice start bounds)
        let n = pulseCount r
            chunk = Chunk start (P.direction first) r (first :| take (n-1) rest) (w :| take (n-1) ws)
        more <- compile (lastTick start r) (drop (n-1) rest)
        pure (chunk:more)
