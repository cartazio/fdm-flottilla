-- Provisional composition of admission, geometry and scalar lookahead inputs.
-- Author: Carter Schonwald
module Fleetholm.Motion.Prepare
    ( Request (..), Problem (..), Assessment (..), Prepared, prepare
    , pathLength, pathSpeed, pathAcceleration, extrusionOf, limitPrepared
    , Joined, preparedOf, constraintsOf, join
    ) where

import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Mechanics
import Fleetholm.Motion.Window qualified as W
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))

-- SpatialRequest carries its geometry policy. FilamentRequest carries requested
-- speed and an auxiliary cruise-acceleration ceiling; its physical limits come
-- from the extruder. No artificial "very large" physical acceleration is needed.
data Request
    = SpatialRequest !J.Spec !E.FilamentTravel
    | FilamentRequest !(Quantity Speed Double) !(Quantity Acceleration Double) !E.FilamentTravel
    deriving (Eq, Show)

data Problem = GeometryProblem J.Problem | ExtrusionProblem E.Problem
    | InvalidRequestedSpeed | InvalidCruiseAcceleration | InvalidAccelerationCeiling | MissingFilamentLimits
    | ConstraintProblem W.ConstraintProblem
    deriving (Eq, Show)

data Assessment a = Assessment ![E.Notice] !(Either (NonEmpty Problem) a)
    deriving (Eq, Show, Functor)

data Prepared
    = Spatial !J.Segment !E.Admission
    | Filament !(Quantity Length Double) !(Quantity Speed Double)
        !(Quantity Acceleration Double) !(Quantity Acceleration Double) !E.Admission
    deriving (Eq, Show)

pathLength :: Prepared -> Quantity Length Double
pathLength (Spatial movement _) = J.segmentLength movement
pathLength (Filament distance _ _ _ _) = distance

pathSpeed :: Prepared -> Quantity Speed Double
pathSpeed (Spatial movement _) = J.segmentSpeed movement
pathSpeed (Filament _ speed _ _ _) = speed

pathAcceleration :: Prepared -> Quantity Acceleration Double
pathAcceleration (Spatial movement _) = J.segmentAcceleration movement
pathAcceleration (Filament _ _ acceleration _ _) = acceleration

extrusionOf :: Prepared -> E.Admission
extrusionOf (Spatial _ extrusion) = extrusion
extrusionOf (Filament _ _ _ _ extrusion) = extrusion

positive :: Double -> Bool
positive x = not (isNaN x || isInfinite x) && x > 0

limitPrepared :: Quantity Speed Double -> Quantity Acceleration Double -> Prepared
    -> Either (NonEmpty Problem) Prepared
limitPrepared speed acceleration movement = case faults of
    p:ps -> Left (p :| ps)
    [] -> case movement of
        Spatial geometry extrusion -> (\g -> Spatial g extrusion) <$>
            first (fmap GeometryProblem) (J.limitSegment speed acceleration geometry)
        Filament distance oldSpeed oldAcceleration cruise extrusion ->
            let clipped = min oldAcceleration acceleration
            in Right (Filament distance (min oldSpeed speed) clipped (min cruise clipped) extrusion)
  where
    faults = [InvalidRequestedSpeed | not (positive (inMillimetresPerSecond speed))]
        ++ [InvalidAccelerationCeiling | not (positive (inMillimetresPerSecondSquared acceleration))]

prepare :: E.Policy -> E.Permission -> Request -> Assessment (Maybe Prepared)
prepare policy permission request = case request of
    SpatialRequest spec amount -> case J.segment spec of
        Left faults -> Assessment [] (Left (GeometryProblem <$> faults))
        Right movement -> case E.admit policy permission (E.Spatial movement) amount of
            E.Assessment notices result -> Assessment notices $ do
                extrusion <- first (fmap ExtrusionProblem) result
                limited <- case E.pathLimits extrusion of
                    Nothing -> Right movement
                    Just (E.Limits speed acceleration) -> first (fmap GeometryProblem)
                        (J.limitSegment speed acceleration movement)
                pure (Just (Spatial limited extrusion))
    FilamentRequest requested cruise amount@(E.FilamentTravel travel) ->
        let E.Assessment notices admission = E.admit policy permission E.FilamentOnly amount
            basic = [InvalidRequestedSpeed | not (positive (inMillimetresPerSecond requested))]
                ++ [InvalidCruiseAcceleration | not (positive (inMillimetresPerSecondSquared cruise))]
            faults = basic ++ either (foldr (\p ps -> ExtrusionProblem p:ps) []) (const []) admission
        in Assessment notices $ case faults of
            p:ps -> Left (p :| ps)
            [] | inMillimetres travel == 0 -> Right Nothing
               | otherwise -> do
                    extrusion <- first (fmap ExtrusionProblem) admission
                    case E.pathLimits extrusion of
                        Nothing -> Left (MissingFilamentLimits :| [])
                        Just (E.Limits speed acceleration) -> Right (Just (Filament
                            (millimetres (abs (inMillimetres travel))) (min requested speed)
                            acceleration (min cruise acceleration) extrusion))

data Joined = Joined !Prepared !(Maybe J.Joined) !W.Constraints deriving (Eq, Show)

preparedOf :: Joined -> Prepared
preparedOf (Joined p _ _) = p

geometryOf :: Joined -> Maybe J.Joined
geometryOf (Joined _ g _) = g

constraintsOf :: Joined -> W.Constraints
constraintsOf (Joined _ _ c) = c

-- A filament-only adjacency imposes a stop. Spatial adjacency combines
-- extrusion speed-jump limits with geometric reachability. This pass is pure;
-- the caller decides which pending predecessor remains after a lazy release.
join :: E.Policy -> Maybe Joined -> Prepared -> Either (NonEmpty Problem) Joined
join policy previous movement = case movement of
    Spatial geometry extrusion -> do
        let predecessor = previous >>= geometryOf
        additional <- case (previous,predecessor) of
            (Just before,Just _) ->
                either (Left . (:| []) . ExtrusionProblem) (Right . (: []))
                    (E.junctionLimit policy (extrusionOf (preparedOf before)) extrusion
                        (squareSpeed (J.segmentSpeed geometry)))
            _ -> Right []
        joined <- first (fmap GeometryProblem) (J.joinSegment predecessor additional geometry)
        pure (Joined movement (Just joined) (J.constraintsOf joined))
    Filament distance speed acceleration cruise _ -> do
        let zero = squareMillimetresPerSquareSecond 0
        bounds <- first (fmap ConstraintProblem) (W.constraints
            (W.Spec zero (squareSpeed speed) (brakingBudget acceleration distance)
                zero (brakingBudget cruise distance)))
        pure (Joined movement Nothing bounds)
