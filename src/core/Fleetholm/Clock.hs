{-# LANGUAGE RoleAnnotations #-}
-- Exact reference mathematics for clock correspondence and counter lifting.
-- Author: Carter Schonwald
module Fleetholm.Clock
    ( Host, Print, Instant, hostTime, printTime, timeCoordinate, after, elapsed
    , Tick, tick, tickCount, TickPosition, tickPosition, tickCoordinate
    , Rate, rate, ticksPerSecond, Problem (..)
    , Clock, clock, anchorTime, anchorTicks, clockRate, toTicks, fromTicks, reanchor, transfer, align
    , floorTick, ceilingTick, truncateTick
    , WireTick, wireTick, wireValue, lowWord, forwardRepresentative, nearestRepresentative
    , TickRange, tickRange, lowerTick, upperTick, Resolution (..), resolve
    ) where

import Fleetholm.Mechanics
import Data.Word (Word32)

data Host
data Print
type role Instant nominal
newtype Instant domain = Instant (Quantity Time Rational) deriving (Eq, Ord, Show)

hostTime :: Quantity Time Rational -> Instant Host
hostTime = Instant

printTime :: Quantity Time Rational -> Instant Print
printTime = Instant

timeCoordinate :: Instant domain -> Quantity Time Rational
timeCoordinate (Instant t) = t

after :: Quantity Time Rational -> Instant domain -> Instant domain
after dt (Instant t) = Instant (add t dt)

elapsed :: Instant domain -> Instant domain -> Quantity Time Rational
elapsed (Instant a) (Instant b) = difference a b

-- Integer clock coordinates relative to an externally chosen epoch. They are
-- not a proof of nonnegative uptime. Distinct device tags cannot be coerced.
type role Tick nominal
newtype Tick device = Tick Integer deriving (Eq, Ord, Show)
type role TickPosition nominal
newtype TickPosition device = TickPosition Rational deriving (Eq, Ord, Show)
type role Rate nominal
newtype Rate device = Rate Rational deriving (Eq, Show)

tick :: Integer -> Tick device
tick = Tick

tickCount :: Tick device -> Integer
tickCount (Tick n) = n

tickPosition :: Rational -> TickPosition device
tickPosition = TickPosition

tickCoordinate :: TickPosition device -> Rational
tickCoordinate (TickPosition p) = p

data Problem = NonPositiveRate | ReversedTickRange deriving (Eq, Show)

-- Device ticks per second, not a dimensionless gain or nominal MCU identity.
rate :: Rational -> Either Problem (Rate device)
rate r | r > 0 = Right (Rate r)
       | otherwise = Left NonPositiveRate

ticksPerSecond :: Rate device -> Rational
ticksPerSecond (Rate r) = r

type role Clock nominal nominal
data Clock domain device = Clock !(Instant domain) !(TickPosition device) !(Rate device)
    deriving (Eq, Show)

clock :: Instant domain -> TickPosition device -> Rate device -> Clock domain device
clock = Clock

anchorTime :: Clock domain device -> Instant domain
anchorTime (Clock t _ _) = t

anchorTicks :: Clock domain device -> TickPosition device
anchorTicks (Clock _ p _) = p

clockRate :: Clock domain device -> Rate device
clockRate (Clock _ _ r) = r

toTicks :: Clock domain device -> Instant domain -> TickPosition device
toTicks (Clock t0 (TickPosition p0) (Rate r)) t = TickPosition (p0 + r * inSeconds (elapsed t t0))

fromTicks :: Clock domain device -> TickPosition device -> Instant domain
fromTicks (Clock t0 (TickPosition p0) (Rate r)) (TickPosition p) = after (seconds ((p-p0)/r)) t0

-- Change the numerical origin without changing the correspondence.
reanchor :: Clock domain device -> Instant domain -> Clock domain device
reanchor c t = Clock t (toTicks c t) (clockRate c)

transfer :: Clock domain first -> Clock domain second -> TickPosition first -> TickPosition second
transfer first second = toTicks second . fromTicks first

-- Compose primary print->ticks, primary ticks->host, secondary host->ticks.
-- No clock sampling, regression, quantization or recalibration policy is hidden
-- in this exact affine composition.
align :: Clock Host primary -> Clock Print primary -> Clock Host secondary -> Clock Print secondary
align primary printing secondary = Clock (anchorTime printing) target (Rate r)
  where
    target = transfer primary secondary (anchorTicks printing)
    r = ticksPerSecond (clockRate printing) * ticksPerSecond (clockRate secondary)
        / ticksPerSecond (clockRate primary)

floorTick, ceilingTick, truncateTick :: TickPosition device -> Tick device
floorTick (TickPosition p) = Tick (floor p)
ceilingTick (TickPosition p) = Tick (ceiling p)
truncateTick (TickPosition p) = Tick (truncate p)

type role WireTick nominal
newtype WireTick device = WireTick Word32 deriving (Eq, Ord, Show)

wireTick :: Word32 -> WireTick device
wireTick = WireTick

wireValue :: WireTick device -> Word32
wireValue (WireTick n) = n

lowWord :: Tick device -> WireTick device
lowWord (Tick n) = WireTick (fromInteger n)

modulus :: Integer
modulus = 4294967296

-- These select representatives, not evidence of a unique epoch. Forward lifting
-- assumes ordered samples separated by less than one full counter period.
forwardRepresentative :: Tick device -> WireTick device -> Tick device
forwardRepresentative (Tick reference) (WireTick low) = Tick (reference + (toInteger low-reference) `mod` modulus)

-- Nearest lifting assumes distance < half a period. At the exact half-period
-- tie the earlier representative matches the pinned host's signed convention.
nearestRepresentative :: Tick device -> WireTick device -> Tick device
nearestRepresentative (Tick reference) (WireTick low) =
    Tick (reference + (toInteger low-reference+modulus `div` 2) `mod` modulus - modulus `div` 2)

type role TickRange nominal
data TickRange device = TickRange !(Tick device) !(Tick device) deriving (Eq, Show)

tickRange :: Tick device -> Tick device -> Either Problem (TickRange device)
tickRange lo hi | lo <= hi = Right (TickRange lo hi)
                | otherwise = Left ReversedTickRange

lowerTick, upperTick :: TickRange device -> Tick device
lowerTick (TickRange lo _) = lo
upperTick (TickRange _ hi) = hi

-- Ambiguous carries the first/last candidate; all candidates are one 2^32
-- period apart. It does not allocate a potentially enormous candidate list.
data Resolution device = NoCandidate | Unique !(Tick device) | Ambiguous !(Tick device) !(Tick device)
    deriving (Eq, Show)

resolve :: TickRange device -> WireTick device -> Resolution device
resolve (TickRange (Tick lo) (Tick hi)) (WireTick low)
    | first > last' = NoCandidate
    | first == last' = Unique (Tick first)
    | otherwise = Ambiguous (Tick first) (Tick last')
  where
    base = toInteger low
    first = base + ((lo-base+modulus-1) `div` modulus)*modulus
    last' = base + ((hi-base) `div` modulus)*modulus
