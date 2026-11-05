{-# LANGUAGE RoleAnnotations #-}
-- Conditional bounds for a constant-rate clock. Author: Carter Schonwald
module Fleetholm.Runtime.ClockBounds
    ( RateBand, rateBand, Problem (..)
    , Observation, observation, counterObservation, earliest, latest, reading
    , Bounds, lower, upper
    , Envelope, begin, refine, predict
    , TimeBounds, earliestTime, latestTime, timeAt
    , Conflict, rejected, prior, assumedRates
    ) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (inSeconds, seconds)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE

data Problem = ReversedRates | ReversedTimes | ReversedReading deriving (Eq, Show)

type role RateBand nominal
data RateBand device = RateBand !(C.Rate device) !(C.Rate device) deriving (Eq, Show)

rateBand :: C.Rate device -> C.Rate device -> Either Problem (RateBand device)
rateBand lo hi
    | C.ticksPerSecond lo <= C.ticksPerSecond hi = Right (RateBand lo hi)
    | otherwise = Left ReversedRates

type role Bounds nominal
data Bounds device = Bounds !(C.TickPosition device) !(C.TickPosition device) deriving (Eq, Show)

lower, upper :: Bounds device -> C.TickPosition device
lower (Bounds lo _) = lo
upper (Bounds _ hi) = hi

type role Observation nominal
data Observation device = Observation !(C.Instant C.Host) !(C.Instant C.Host) !(Bounds device)
    deriving (Eq, Show)

-- The caller supplies a sample-time bracket, not transport metadata presumed
-- to be one. The clock reading lies somewhere in this closed interval.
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

-- Coordinates in ticks/second and ticks at the envelope's host-time anchor.
-- The private slope is closed under convex interpolation of positive rates.
type role Slope nominal
newtype Slope device = Slope Rational deriving (Eq, Show)
data Vertex device = Vertex !(Slope device) !(C.TickPosition device) deriving (Eq, Show)

type role Envelope nominal
data Envelope device = Envelope !(RateBand device) !(C.Instant C.Host) !(NonEmpty (Vertex device)) !(NonEmpty (Observation device))
    deriving (Eq, Show)

type role Conflict nominal
data Conflict device = Conflict !(RateBand device) !(Observation device) !(NonEmpty (Observation device)) deriving (Eq, Show)

rejected :: Conflict device -> Observation device
rejected (Conflict _ o _) = o

-- Provenance of the contradiction, not a claimed minimal unsatisfiable core.
prior :: Conflict device -> NonEmpty (Observation device)
prior (Conflict _ _ observations) = observations

assumedRates :: Conflict device -> RateBand device
assumedRates (Conflict rates _ _) = rates

begin :: RateBand device -> Observation device -> Envelope device
begin rates@(RateBand lo hi) o = Envelope rates (earliest o) vertices (o :| [])
  where
    rlo = C.ticksPerSecond lo
    rhi = C.ticksPerSecond hi
    dt = inSeconds (C.elapsed (latest o) (earliest o))
    l = C.tickCoordinate (lower (reading o))
    u = C.tickCoordinate (upper (reading o))
    vertex r b = Vertex (Slope r) (C.tickPosition b)
    vertices = vertex rlo (l-rlo*dt) :| [vertex rhi (l-rhi*dt), vertex rhi u, vertex rlo u]

-- For c(t)=b+r*(t-anchor), r>0, an observation [l,u] at some t in
-- [s,e] is compatible exactly when c(s)<=u and c(e)>=l.
-- Intersect these half-planes with the current feasible polygon. A line or
-- single point remains meaningful; an empty region is an explicit conflict.
refine :: Observation device -> Envelope device -> Either (Conflict device) (Envelope device)
refine o (Envelope rates anchor vertices observations) = case NE.nonEmpty clipped of
    Nothing -> Left (Conflict rates o observations)
    Just vs -> Right (Envelope rates anchor vs (observations <> (o :| [])))
  where
    start v = C.tickCoordinate (at anchor (earliest o) v) - C.tickCoordinate (upper (reading o))
    end v = C.tickCoordinate (lower (reading o)) - C.tickCoordinate (at anchor (latest o) v)
    clipped = clip end (clip start (NE.toList vertices))

predict :: Envelope device -> C.Instant C.Host -> Bounds device
predict (Envelope _ anchor vertices _) t = Bounds (minimum positions) (maximum positions)
  where positions = fmap (at anchor t) vertices

data TimeBounds = TimeBounds !(C.Instant C.Host) !(C.Instant C.Host) deriving (Eq, Show)

earliestTime, latestTime :: TimeBounds -> C.Instant C.Host
earliestTime (TimeBounds lo _) = lo
latestTime (TimeBounds _ hi) = hi

-- Invert the whole feasible set, retaining rate/offset correlation. Positive
-- rates make (target-offset)/rate a linear-fractional function whose extrema
-- occur at polygon vertices, including degenerate segments and points.
timeAt :: Envelope device -> C.TickPosition device -> TimeBounds
timeAt (Envelope _ anchor vertices _) target = TimeBounds (minimum times) (maximum times)
  where
    times = fmap inverse vertices
    inverse (Vertex (Slope r) b) = C.after (seconds ((C.tickCoordinate target-C.tickCoordinate b)/r)) anchor

at :: C.Instant C.Host -> C.Instant C.Host -> Vertex device -> C.TickPosition device
at anchor t (Vertex (Slope r) b) = C.tickPosition (C.tickCoordinate b + r*inSeconds (C.elapsed t anchor))

-- Exact half-plane clipping. Residuals are measured in device ticks. Removing
-- duplicate vertices keeps degenerate point/segment intersections usable.
clip :: (Vertex device -> Rational) -> [Vertex device] -> [Vertex device]
clip _ [] = []
clip residual vertices@(first:rest) = nub (concatMap edge (zip vertices (rest ++ [first])))
  where
    edge (a,b) = case (fa <= 0, fb <= 0) of
        (True,True) -> [b]
        (True,False) -> [crossing]
        (False,True) -> [crossing,b]
        (False,False) -> []
      where
        fa = residual a
        fb = residual b
        -- Evaluated only for a crossing, so fa-fb is nonzero.
        crossing = interpolate (fa/(fa-fb)) a b

interpolate :: Rational -> Vertex device -> Vertex device -> Vertex device
interpolate weight (Vertex (Slope ra) a) (Vertex (Slope rb) b) =
    Vertex (Slope (ra+weight*(rb-ra))) (C.tickPosition (x+weight*(y-x)))
  where
    x = C.tickCoordinate a
    y = C.tickCoordinate b
