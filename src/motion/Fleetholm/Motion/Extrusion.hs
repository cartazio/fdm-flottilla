-- Provisional host extrusion admission. Author: Carter Schonwald
-- Source behavior: pinned klippy/kinematics/extruder.py check_move/calc_junction.
-- No heater ownership, pressure-advance algorithm, trap queue, or device effects.
module Fleetholm.Motion.Extrusion
    ( FilamentTravel (..), Path (..), Permission (..), Spec (..), Policy, policy
    , Problem (..), Notice (..), Assessment (..), Admission
    , Limits (..), pathLimits, filamentPerPath, pressureAdvanceEligible
    , admit, junctionLimit
    ) where

import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Mechanics
import Data.List.NonEmpty (NonEmpty (..))

-- Assignment of a role, not validation: signed filament displacement is valid.
newtype FilamentTravel = FilamentTravel (Quantity Length Double)
    deriving (Eq, Show)

-- Spatial length comes from validated geometry. A filament-only move uses
-- absolute filament travel as its scalar path; a zero amount has no motion.
data Path = Spatial !J.Segment | FilamentOnly deriving (Eq, Show)
data Permission = Cold | Ready deriving (Eq, Show)

data Spec = Spec
    { nozzleDiameter :: !(Quantity Length Double)
    , filamentArea :: !(Quantity Area Double)
    , maximumCrossSection :: !(Quantity Area Double)
    , filamentSpeedLimit :: !(Quantity Speed Double)
    , filamentAccelerationLimit :: !(Quantity Acceleration Double)
    , maximumFilamentTravel :: !(Quantity Length Double)
    , instantaneousFilamentSpeed :: !(Quantity Speed Double)
    } deriving (Eq, Show)

data Policy = Policy !Spec !Double deriving (Eq, Show)

data Problem = InvalidNozzleDiameter | InvalidFilamentArea | InvalidCrossSection
    | InvalidFilamentSpeed | InvalidFilamentAcceleration | InvalidFilamentDistance
    | InvalidInstantaneousSpeed | UnrepresentableRatio | UnrepresentableLimits
    | InvalidFilamentTravel | TooCold | ExcessiveFilamentTravel | ExcessiveCrossSection
    | InvalidJunctionCeiling
    deriving (Eq, Show)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

positive :: Double -> Bool
positive x = finite x && x > 0

nonnegative :: Double -> Bool
nonnegative x = finite x && x >= 0

policy :: Spec -> Either (NonEmpty Problem) Policy
policy spec = case faults of
    p:ps -> Left (p :| ps)
    [] | positive maximumRatio -> Right (Policy spec maximumRatio)
       | otherwise -> Left (UnrepresentableRatio :| [])
  where
    maximumRatio = ratio (maximumCrossSection spec) (filamentArea spec)
    faults = [InvalidNozzleDiameter | not (positive (inMillimetres (nozzleDiameter spec)))]
        ++ [InvalidFilamentArea | not (positive (inSquareMillimetres (filamentArea spec)))]
        ++ [InvalidCrossSection | not (positive (inSquareMillimetres (maximumCrossSection spec)))]
        ++ [InvalidFilamentSpeed | not (positive (inMillimetresPerSecond (filamentSpeedLimit spec)))]
        ++ [InvalidFilamentAcceleration | not (positive (inMillimetresPerSecondSquared (filamentAccelerationLimit spec)))]
        ++ [InvalidFilamentDistance | not (nonnegative (inMillimetres (maximumFilamentTravel spec)))]
        ++ [InvalidInstantaneousSpeed | not (nonnegative (inMillimetresPerSecond (instantaneousFilamentSpeed spec)))]

data Limits = Limits
    { pathSpeedLimit :: !(Quantity Speed Double)
    , pathAccelerationLimit :: !(Quantity Acceleration Double)
    } deriving (Eq, Show)

-- The constructor is private: the ratio is derived from the two lengths.
newtype FilamentPerPath = FilamentPerPath Double deriving (Eq, Show)
data Admission = Admission !FilamentPerPath !(Maybe Limits) !Bool deriving (Eq, Show)

filamentPerPath :: Admission -> Double
filamentPerPath (Admission (FilamentPerPath r) _ _) = r

pathLimits :: Admission -> Maybe Limits
pathLimits (Admission _ limits _) = limits

pressureAdvanceEligible :: Admission -> Bool
pressureAdvanceEligible (Admission _ _ eligible) = eligible

data Notice = SmallDepositException deriving (Eq, Show)
-- Typed core diagnostics carry no invented source location. A frontend may
-- attach its own provenance. Notices survive independent admission failures.
data Assessment = Assessment ![Notice] !(Either (NonEmpty Problem) Admission)
    deriving (Eq, Show)

admit :: Policy -> Permission -> Path -> FilamentTravel -> Assessment
admit (Policy spec maximumRatio) permission path (FilamentTravel amount)
    | not (finite e) = Assessment [] (Left (InvalidFilamentTravel :| []))
    | e == 0 = Assessment [] (Right (Admission (FilamentPerPath 0) Nothing False))
    | not (finite r) || r == 0 = Assessment [] (Left (UnrepresentableRatio :| []))
    | otherwise = Assessment notices $ case faults of
        p:ps -> Left (p :| ps)
        [] -> Right (Admission (FilamentPerPath r) limits (planar && r > 0))
  where
    e = inMillimetres amount
    (distance,planar) = case path of
        FilamentOnly -> (abs e,False)
        Spatial movement ->
            let J.Vector3 x y _ = J.unitDirection movement
            in (inMillimetres (J.segmentLength movement), x /= 0 || y /= 0)
    r = e*(1/distance)
    restricted = not planar || r < 0
    excessive = not restricted && r > maximumRatio
    small = amount <= scale maximumRatio (nozzleDiameter spec)
    notices = [SmallDepositException | excessive && small]
    v = scale (1/abs r) (filamentSpeedLimit spec)
    a = scale (1/abs r) (filamentAccelerationLimit spec)
    limits = if restricted then Just (Limits v a) else Nothing
    faults = [TooCold | permission == Cold]
        ++ [ExcessiveFilamentTravel | restricted && abs e > inMillimetres (maximumFilamentTravel spec)]
        ++ [ExcessiveCrossSection | excessive && not small]
        ++ [UnrepresentableLimits | restricted && not
                (positive (inMillimetresPerSecond v) && positive (inMillimetresPerSecondSquared a))]

-- At shared path speed v, the filament-speed jump is (r_next-r_prev)*v.
-- Intersect that bound with the caller's finite ceiling, without infinity as
-- an unconstrained sentinel. Equal ratios leave the ceiling unchanged.
junctionLimit :: Policy -> Admission -> Admission -> Quantity SquaredSpeed Double
    -> Either Problem (Quantity SquaredSpeed Double)
junctionLimit (Policy spec _) before after ceiling'
    | not (nonnegative cap) = Left InvalidJunctionCeiling
    | not (finite change) = Left UnrepresentableRatio
    | change == 0 = Right ceiling'
    | speed >= sqrt cap = Right ceiling'
    | otherwise = Right (squareMillimetresPerSquareSecond (min cap (speed*speed)))
  where
    cap = inSquareMillimetresPerSquareSecond ceiling'
    change = abs (filamentPerPath after-filamentPerPath before)
    speed = inMillimetresPerSecond (instantaneousFilamentSpeed spec)/change
