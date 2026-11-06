-- Exact geometric and piecewise-dynamic admission after motion transforms.
-- Author: Carter Schonwald
module Fleetholm.Motion.Audit
    ( Coordinate (..), Constraint (..), Limits, limits, constraints, fromMachine, LimitProblem (..)
    , Witness, localTime, value, Extrema, minimumAt, maximumAt, positionRange, velocityRange
    , Violation (..), checkPhase, JoinPolicy (..), Evidence (..), Finding (..), observedAt
    , JoinScope (..), Report (..), Admitted, admittedTrack, admittedLimits, admittedTransform
    , admittedJoinPolicy, admittedJoinScope, admit, admitWith, steps
    ) where

import Fleetholm.Clock qualified as K
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Policy (JoinPolicy (..))
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.ShapedPath qualified as H
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Vector (Vector3 (..))
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Fleetholm.IR qualified as IR

type TimeQ = Quantity Time Rational
type LengthQ = Quantity Length Rational
type SpeedQ = Quantity Speed Rational
type AccelerationQ = Quantity Acceleration Rational
type Velocity = IR.XYZE SpeedQ

data Coordinate = ToolX | ToolY | ToolZ | Extrusion | MotorA | MotorB | MotorZ deriving (Eq, Show)
data Constraint = Within !Coordinate !LengthQ !LengthQ
    | SpeedAtMost !Coordinate !SpeedQ | AccelerationAtMost !Coordinate !AccelerationQ
    | SpatialSpeedAtMost !SpeedQ | SpatialAccelerationAtMost !AccelerationQ
    deriving (Eq, Show)
newtype Limits = Limits [Constraint] deriving (Eq, Show)
instance Semigroup Limits where
    Limits xs <> Limits ys = Limits (xs ++ ys)
instance Monoid Limits where
    mempty = Limits []
data LimitProblem = ReversedPositionBounds !Int !Coordinate
    | NegativeSpeedLimit !Int | NegativeAccelerationLimit !Int deriving (Eq, Show)

-- Zero is a meaningful limit (a coordinate must remain stationary). Rational
-- inputs are finite; independently malformed constraints accumulate.
limits :: Foldable f => f Constraint -> Either (NonEmpty LimitProblem) Limits
limits input = case concatMap validate (zip [0..] cs) of
    [] -> Right (Limits cs)
    problem:rest -> Left (problem :| rest)
  where
    cs = toList input
    validate (i,c) = case c of
        Within coordinate lo hi -> [ReversedPositionBounds i coordinate | lo > hi]
        SpeedAtMost _ cap -> [NegativeSpeedLimit i | cap < millimetresPerSecond 0]
        AccelerationAtMost _ cap -> [NegativeAccelerationLimit i | cap < millimetresPerSecondSquared 0]
        SpatialSpeedAtMost cap -> [NegativeSpeedLimit i | cap < millimetresPerSecond 0]
        SpatialAccelerationAtMost cap -> [NegativeAccelerationLimit i | cap < millimetresPerSecondSquared 0]

constraints :: Limits -> [Constraint]
constraints (Limits cs) = cs

-- Exact encodings of already-validated finite machine configuration. This is
-- whole-path workspace admission, stronger than Machine.admit's moving-axis
-- destination contract. Spatial, extruder and motor limits must be supplied
-- separately when desired; the source model does not contain them.
fromMachine :: M.Machine -> Limits
fromMachine model = Limits [within ToolX x,within ToolY y,within ToolZ z,
    SpeedAtMost ToolZ (millimetresPerSecond (toRational (inMillimetresPerSecond speed))),
    AccelerationAtMost ToolZ (millimetresPerSecondSquared (toRational (inMillimetresPerSecondSquared acceleration)))]
  where
    Vector3 x y z = M.workspace model
    M.Limits speed acceleration = M.verticalLimits model
    within coordinate interval =
        let (lo,hi) = M.intervalBounds interval
        in Within coordinate (millimetres (toRational (inMillimetres lo))) (millimetres (toRational (inMillimetres hi)))

data Witness d = Witness !TimeQ !(Quantity d Rational) deriving (Eq, Show)
localTime :: Witness d -> TimeQ
localTime (Witness t _) = t
value :: Witness d -> Quantity d Rational
value (Witness _ x) = x
data Extrema d = Extrema !(Witness d) !(Witness d) deriving (Eq, Show)
minimumAt, maximumAt :: Extrema d -> Witness d
minimumAt (Extrema low _) = low
maximumAt (Extrema _ high) = high

coordinateValue :: M.Transform -> Coordinate -> IR.XYZE (Quantity d Rational) -> Quantity d Rational
coordinateValue transform coordinate p@(IR.XYZE x y z e) = case coordinate of
    ToolX -> x
    ToolY -> y
    ToolZ -> z
    Extrusion -> e
    MotorA -> P.component transform P.MotorA p
    MotorB -> P.component transform P.MotorB p
    MotorZ -> P.component transform P.MotorZ p

extrema :: NonEmpty (Witness d) -> Extrema d
extrema (first :| rest) = foldl' step (Extrema first first) rest
  where
    step (Extrema lo hi) x = Extrema
        (if value x < value lo then x else lo) (if value x > value hi then x else hi)

-- Quadratic position: endpoints plus the interior zero of affine velocity.
-- Ties retain the earliest candidate (the endpoints are ordered first).
positionRange :: M.Transform -> Coordinate -> P.Phase -> Extrema Length
positionRange transform coordinate phase = extrema (at (seconds 0) :| (at dt : map at interior))
  where
    project = coordinateValue transform coordinate
    p = project (P.startsFrom phase)
    v = coordinateValue transform coordinate (P.phaseVelocity phase)
    a = coordinateValue transform coordinate (P.phaseAcceleration phase)
    dt = P.phaseDuration phase
    turn = seconds (-inMillimetresPerSecond v / inMillimetresPerSecondSquared a)
    interior = [turn | a /= millimetresPerSecondSquared 0, turn > seconds 0, turn < dt]
    at t = Witness t (add p (acceleratedDistance v a t))

velocityRange :: M.Transform -> Coordinate -> P.Phase -> Extrema Speed
velocityRange transform coordinate phase = extrema
    (Witness (seconds 0) v :| [Witness dt (advanceSpeed v a dt)])
  where
    v = coordinateValue transform coordinate (P.phaseVelocity phase)
    a = coordinateValue transform coordinate (P.phaseAcceleration phase)
    dt = P.phaseDuration phase

data Violation = BelowPosition !Coordinate !LengthQ !(Witness Length)
    | AbovePosition !Coordinate !LengthQ !(Witness Length)
    | SpeedExceeded !Coordinate !SpeedQ !(Witness Speed)
    | AccelerationExceeded !Coordinate !AccelerationQ !AccelerationQ
    | SpatialSpeedExceeded !SpeedQ !TimeQ !(Vector3 SpeedQ)
    | SpatialAccelerationExceeded !AccelerationQ !(Vector3 AccelerationQ)
    | VelocityJump !Velocity !Velocity
    deriving (Eq, Show)

absolute :: Quantity d Rational -> Quantity d Rational
absolute x | x < scale 0 x = scale (-1) x
           | otherwise = x
xyz :: IR.XYZE a -> Vector3 a
xyz (IR.XYZE x y z _) = Vector3 x y z
velocityAt :: P.Phase -> TimeQ -> Velocity
velocityAt phase t = advanceSpeed <$> P.phaseVelocity phase <*> P.phaseAcceleration phase <*> pure t
speedNorm2 :: Vector3 SpeedQ -> Quantity SquaredSpeed Rational
speedNorm2 = foldl' add (squareMillimetresPerSquareSecond 0) . fmap squareSpeed

-- Normalize by a nonzero, same-dimension bound: every squared ratio is
-- dimensionless. The zero-bound branch admits only the zero vector.
normExceeded :: Quantity d Rational -> Vector3 (Quantity d Rational) -> Bool
normExceeded cap values
    | cap == scale 0 cap = any (/= cap) values
    | otherwise = sum [r*r | q <- toList values, let r = ratio q cap] > 1

checkPhase :: Limits -> M.Transform -> P.Phase -> [Violation]
checkPhase (Limits cs) transform phase = concatMap check cs
  where
    check constraint = case constraint of
        Within coordinate lo hi ->
            let range = positionRange transform coordinate phase
            in [BelowPosition coordinate lo (minimumAt range) | value (minimumAt range) < lo]
                ++ [AbovePosition coordinate hi (maximumAt range) | value (maximumAt range) > hi]
        SpeedAtMost coordinate cap ->
            let range = velocityRange transform coordinate phase
                a = minimumAt range
                b = maximumAt range
                witness = if absolute (value a) > absolute (value b) then a
                    else if absolute (value a) < absolute (value b) then b
                    else if localTime a <= localTime b then a else b
            in [SpeedExceeded coordinate cap witness | absolute (value witness) > cap]
        AccelerationAtMost coordinate cap ->
            let actual = coordinateValue transform coordinate (P.phaseAcceleration phase)
            in [AccelerationExceeded coordinate cap actual | absolute actual > cap]
        SpatialSpeedAtMost cap ->
            let start = xyz (P.phaseVelocity phase)
                end = xyz (velocityAt phase (P.phaseDuration phase))
                (time,actual) = if speedNorm2 start >= speedNorm2 end then (seconds 0,start)
                    else (P.phaseDuration phase,end)
            in [SpatialSpeedExceeded cap time actual | normExceeded cap actual]
        SpatialAccelerationAtMost cap ->
            let actual = xyz (P.phaseAcceleration phase)
            in [SpatialAccelerationExceeded cap actual | normExceeded cap actual]

data Evidence = InitialPosition
    | PieceContributions !(NonEmpty H.Contribution)
    | Junction !(Maybe (NonEmpty H.Contribution)) !(Maybe (NonEmpty H.Contribution))
    deriving (Eq, Show)
data Finding = Finding
    { intervalStart :: !TimeQ, evidence :: !Evidence, violation :: !Violation }
    deriving (Eq, Show)
observedAt :: Finding -> TimeQ
observedAt (Finding base _ problem) = add base $ case problem of
    BelowPosition _ _ witness -> localTime witness
    AbovePosition _ _ witness -> localTime witness
    SpeedExceeded _ _ witness -> localTime witness
    SpatialSpeedExceeded _ t _ -> t
    _ -> seconds 0

data Report a = Report [Finding] (Either (NonEmpty Finding) a) deriving (Show, Functor)
data JoinScope = SpatialCoordinates | AllCoordinates deriving (Eq, Show)
data Admitted = Admitted !JoinScope !JoinPolicy !Limits !M.Transform !H.Track deriving (Eq, Show)
admittedTrack :: Admitted -> H.Track
admittedTrack (Admitted _ _ _ _ track) = track
admittedLimits :: Admitted -> Limits
admittedLimits (Admitted _ _ ls _ _) = ls
admittedTransform :: Admitted -> M.Transform
admittedTransform (Admitted _ _ _ transform _) = transform
admittedJoinPolicy :: Admitted -> JoinPolicy
admittedJoinPolicy (Admitted _ policy _ _ _) = policy
admittedJoinScope :: Admitted -> JoinScope
admittedJoinScope (Admitted scope _ _ _ _) = scope

-- Admission is relative to exactly these constraints, transform and join policy.
-- It does not certify homing, collisions, physical tracking, jerk or MCU timing.
-- WarnVelocityJumps checks piecewise acceleration only, not a global bound.
admit :: JoinPolicy -> Limits -> M.Transform -> H.Track -> Report Admitted
admit = admitWith AllCoordinates

-- A separately compiled extrusion branch has its own continuity obligation.
-- Scope selects velocity joins only; every supplied constraint is still checked.
admitWith :: JoinScope -> JoinPolicy -> Limits -> M.Transform -> H.Track -> Report Admitted
admitWith scope policy ls transform track = Report warnings $ case sortOn observedAt errors of
    [] -> Right (Admitted scope policy ls transform track)
    problem:rest -> Left (problem :| rest)
  where
    ps = H.pieces track
    phaseFaults = [Finding (H.begins piece) (PieceContributions (H.contributions piece)) problem |
        piece <- ps, problem <- checkPhase ls transform (H.polynomial piece)]
    emptyFaults = [Finding (seconds 0) InitialPosition problem | null ps,
        Within coordinate lo hi <- constraints ls,
        let actual = coordinateValue transform coordinate (H.initialPosition track),
        problem <- [BelowPosition coordinate lo (Witness (seconds 0) actual) | actual < lo]
            ++ [AbovePosition coordinate hi (Witness (seconds 0) actual) | actual > hi]]
    resting = pure (millimetresPerSecond 0)
    jumps = case ps of
        [] -> []
        first:rest ->
            jump (H.begins first) Nothing (Just (H.contributions first)) resting (P.phaseVelocity (H.polynomial first))
            ++ concat [jump (H.begins next) (Just (H.contributions previous)) (Just (H.contributions next))
                (velocityAt (H.polynomial previous) (P.phaseDuration (H.polynomial previous)))
                (P.phaseVelocity (H.polynomial next)) | (previous,next) <- zip ps rest]
            ++ let final = NE.last (first :| rest) in jump (H.duration track) (Just (H.contributions final)) Nothing
                    (velocityAt (H.polynomial final) (P.phaseDuration (H.polynomial final))) resting
    jump t before after v w = [Finding t (Junction before after) (VelocityJump v w) | not (same v w)]
    same v@(IR.XYZE x y z _) w@(IR.XYZE a b c _) = case scope of
        AllCoordinates -> v == w
        SpatialCoordinates -> (x,y,z) == (a,b,c)
    warnings = case policy of WarnVelocityJumps -> jumps; RequireContinuousVelocity -> []
    errors = phaseFaults ++ emptyFaults ++ case policy of WarnVelocityJumps -> []; RequireContinuousVelocity -> jumps

-- The admitted transform travels with the path; this adapter cannot substitute
-- different actuator kinematics after admission. Grid/clock contracts are separate.
steps :: P.Channel -> S.Precision -> S.Grid Length actuator -> S.StepIndex actuator
    -> K.Instant K.Print -> Admitted -> Either S.Problem ([H.StepEvent actuator],S.Cursor Length actuator)
steps channel precision grid initial origin (Admitted _ _ _ transform track) =
    H.steps transform channel precision grid initial origin track
