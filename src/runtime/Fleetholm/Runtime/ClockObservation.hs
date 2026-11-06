{-# LANGUAGE RoleAnnotations #-}
-- Shared evidence vocabulary; choosing it does not choose a clock model.
-- Author: Carter Schonwald
module Fleetholm.Runtime.ClockObservation
    ( RateBand, rateBand, lowerRate, upperRate, Problem (..)
    , Observation, observation, counterObservation, earliest, latest, reading
    , Bounds, hull, lower, upper ) where

import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Clock qualified as C

data Problem = ReversedRates | ReversedTimes | ReversedReading deriving (Eq,Show)
type role RateBand nominal
data RateBand device = RateBand !(C.Rate device) !(C.Rate device) deriving (Eq,Show)
rateBand :: C.Rate device -> C.Rate device -> Either Problem (RateBand device)
rateBand lo hi
    | C.ticksPerSecond lo <= C.ticksPerSecond hi = Right (RateBand lo hi)
    | otherwise = Left ReversedRates
lowerRate, upperRate :: RateBand device -> C.Rate device
lowerRate (RateBand lo _) = lo
upperRate (RateBand _ hi) = hi

type role Bounds nominal
data Bounds device = Bounds !(C.TickPosition device) !(C.TickPosition device) deriving (Eq,Show)
lower, upper :: Bounds device -> C.TickPosition device
lower (Bounds lo _) = lo
upper (Bounds _ hi) = hi
hull :: NonEmpty (C.TickPosition device) -> Bounds device
hull points = Bounds (minimum points) (maximum points)

type role Observation nominal
data Observation device = Observation !(C.Instant C.Host) !(C.Instant C.Host) !(Bounds device) deriving (Eq,Show)

-- Caller-supplied sample-time bracket and reading interval. Neither the
-- nominal frequency nor transport metadata alone establishes these bounds.
observation :: C.Instant C.Host -> C.Instant C.Host -> C.TickPosition device -> C.TickPosition device
    -> Either (NonEmpty Problem) (Observation device)
observation start end lo hi = case [ReversedTimes | start > end] ++ [ReversedReading | lo > hi] of
    [] -> Right (Observation start end (Bounds lo hi))
    p:ps -> Left (p :| ps)

-- Conservative closed enclosure of the floor-counter cell [k,k+1).
counterObservation :: C.Instant C.Host -> C.Instant C.Host -> C.Tick device
    -> Either (NonEmpty Problem) (Observation device)
counterObservation start end count = observation start end (C.tickPosition k) (C.tickPosition (k+1))
  where k = fromInteger (C.tickCount count)
earliest, latest :: Observation device -> C.Instant C.Host
earliest (Observation start _ _) = start
latest (Observation _ end _) = end
reading :: Observation device -> Bounds device
reading (Observation _ _ bounds) = bounds
