-- Shared placement of finite spatial and extrusion transforms.
-- Author: Carter Schonwald
-- Provisional: barriers drain both rest-extended branches independently.
module Fleetholm.Motion.Schedule
    ( Transforms (..), Admission (..), Report (..), Notice (..), Problem (..), compile
    , Schedule, batches, duration, Batch, sourceFrom, nominalDuration
    , outputFrom, outputUntil, leadTime, tailTime, spatialOrigin, pressureOrigin
    , Attribution (..), Event (..), StepProblem (..), steps
    ) where

import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence qualified as Seq
import Data.Traversable (mapAccumL)
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic (Located (..), Span)
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics
import Fleetholm.Motion.Audit qualified as A
import Fleetholm.Motion.InputShaper qualified as I
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.Pressure.Advance qualified as PA
import Fleetholm.Motion.Pressure.Audit qualified as EA
import Fleetholm.Motion.Pressure.Path qualified as E
import Fleetholm.Motion.ShapedPath qualified as H
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Vector (Vector3)

type TimeQ = Quantity Time Rational

data Transforms = Transforms
    { spatialKernels :: !(Vector3 I.Kernel), pressureAdvance :: !TimeQ
    , pressureMode :: !PA.Mode, pressureMethod :: !PA.Method } deriving (Eq, Show)
data Admission = Admission
    { kinematics :: !M.Transform, spatialLimits :: !A.Limits, extrusionLimits :: !EA.Limits
    , joins :: !A.JoinPolicy } deriving (Eq, Show)

data Notice = SpatialNotice !Int !A.Finding | ExtrusionNotice !Int !EA.Finding deriving (Eq, Show)
data Problem = ShapingProblem !Int !H.Problem | PressureProblem !Int !E.Problem
    | SpatialProblem !Int !A.Finding | ExtrusionProblem !Int !EA.Finding
    | MisplacedExtrusionConstraint !A.Constraint deriving (Eq, Show)
data Report a = Report [Notice] (Either (NonEmpty Problem) a) deriving (Show, Functor)

-- Placement is metadata held inside an opaque batch, not an editable schedule.
data Placement = Placement
    { nominalStart :: !TimeQ, nominalLength :: !TimeQ, begins :: !TimeQ, ends :: !TimeQ
    , leading :: !TimeQ, trailing :: !TimeQ, spatialStart :: !TimeQ, pressureStart :: !TimeQ }
    deriving (Eq, Show)
data Batch = Batch !Placement !A.Admitted !EA.Admitted !E.Output !(Maybe Span) deriving (Eq, Show)
data PreparedBatch = PreparedBatch !P.Batch !A.Admitted !EA.Admitted !E.Output
data Schedule = Schedule !M.Transform !(IR.XYZE (Quantity Length Rational)) !TimeQ !(NonEmpty Batch)
    deriving (Eq, Show)

batches :: Schedule -> NonEmpty Batch
batches (Schedule _ _ _ bs) = bs
duration :: Schedule -> TimeQ
duration (Schedule _ _ dt _) = dt
placement :: Batch -> Placement
placement (Batch p _ _ _ _) = p
sourceFrom, nominalDuration, outputFrom, outputUntil, leadTime, tailTime, spatialOrigin, pressureOrigin :: Batch -> TimeQ
sourceFrom = nominalStart . placement
nominalDuration = nominalLength . placement
outputFrom = begins . placement
outputUntil = ends . placement
leadTime = leading . placement
tailTime = trailing . placement
spatialOrigin = spatialStart . placement
pressureOrigin = pressureStart . placement

-- Accumulate independent failures. Dependent transforms still stop when their
-- input is unavailable. This is intentionally not a Monad instance.
pair :: Either (NonEmpty e) a -> Either (NonEmpty e) b -> Either (NonEmpty e) (a,b)
pair (Left a) (Left b) = Left (a <> b)
pair (Left a) _ = Left a
pair _ (Left b) = Left b
pair (Right a) (Right b) = Right (a,b)

collect :: NonEmpty (Either (NonEmpty e) a) -> Either (NonEmpty e) (NonEmpty a)
collect (x :| xs) = uncurry (:|) <$> pair x (foldr (\a b -> uncurry (:) <$> pair a b) (Right []) xs)

compile :: Transforms -> Admission -> P.Track -> Report Schedule
compile transforms admission source = Report warnings $ do
    (_,drafts) <- pair validConstraints (collect (snd <$> attempts))
    let (total,placed) = mapAccumL place (seconds 0) drafts
    pure (Schedule (kinematics admission) (P.initialPosition source) total placed)
  where
    attempts = snd (mapAccumL (\i batch -> (i+1,attempt i batch)) 0 (P.splitAtBarriers source))
    warnings = concatMap fst attempts
    validConstraints = case [MisplacedExtrusionConstraint c | c <- A.constraints (spatialLimits admission), extrusionConstraint c] of
        [] -> Right ()
        p:ps -> Left (p :| ps)
    extrusionConstraint (A.Within A.Extrusion _ _) = True
    extrusionConstraint (A.SpeedAtMost A.Extrusion _) = True
    extrusionConstraint (A.AccelerationAtMost A.Extrusion _) = True
    extrusionConstraint _ = False
    attempt i batch =
        let track = P.batchTrack batch
            spatial = case H.shape H.ContinuousAnnotations (spatialKernels transforms) track of
                Left problem -> ([],Left (ShapingProblem i problem :| []))
                Right shaped -> case A.admitWith A.SpatialCoordinates (joins admission) (spatialLimits admission) (kinematics admission) shaped of
                    A.Report notices result -> (map (SpatialNotice i) notices,first (fmap (SpatialProblem i)) result)
            extrusion = case E.prepare (pressureAdvance transforms) track of
                Left problems -> ([],Left (fmap (PressureProblem i) problems))
                Right prepared ->
                    let output = E.compile (pressureMethod transforms) (pressureMode transforms) prepared
                    in case EA.admit (joins admission) (extrusionLimits admission) (E.compiled output) of
                        EA.Report notices result -> (map (ExtrusionNotice i) notices,
                            (,output) <$> first (fmap (ExtrusionProblem i)) result)
            assemble (xyz,(filament,output)) = PreparedBatch batch xyz filament output
        in (fst spatial ++ fst extrusion,assemble <$> pair (snd spatial) (snd extrusion))
    place start (PreparedBatch batch spatial extrusion output) =
        let dt = P.duration (P.batchTrack batch)
            supports = I.support <$> toList (spatialKernels transforms)
            xyzLead = if dt == seconds 0 then seconds 0 else maximum (seconds 0 : map I.future supports)
            xyzTail = if dt == seconds 0 then seconds 0 else maximum (seconds 0 : map I.past supports)
            curve = E.compiled output
            lead = max xyzLead (scale (-1) (PA.compiledBegin curve))
            tailLength = max xyzTail (difference (PA.compiledEnd curve) dt)
            nominalZero = add start lead
            end = add nominalZero (add dt tailLength)
            p = Placement (P.batchOffset batch) dt start end lead tailLength
                (difference nominalZero xyzLead) (add nominalZero (PA.compiledBegin curve))
        in (end,Batch p spatial extrusion output (P.batchBarrier batch))

data Attribution = Spatial !(NonEmpty H.Contribution) | Extrusion ![E.Attribution] deriving (Eq, Show)
data Event actuator = Crossing !Attribution !(S.Crossing Length actuator) | Await !(Located (Clock.Instant Clock.Print))
    deriving (Eq, Show)
data StepProblem = CrossingProblem !S.Problem | AttributionProblem !E.AttributionProblem
    | ReversedPlacement deriving (Eq, Show)

-- Each branch has its own support origin, but nominal time is shared. Constant
-- padding preserves position and step cell; it contributes time, never pulses.
-- Only admitted curves reach this function. Attribution remains many-to-many.
steps :: P.Channel -> S.Precision -> S.Grid Length actuator -> S.StepIndex actuator -> Clock.Instant Clock.Print
    -> Schedule -> Either StepProblem ([Event actuator],S.Cursor Length actuator)
steps channel precision grid initial origin (Schedule transform position _ bs) = do
    cursor <- first CrossingProblem (S.start grid initial origin (P.component transform channel position))
    (output,final) <- foldM consume (Seq.empty,cursor) bs
    pure (toList output,final)
  where
    at t = Clock.after t origin
    consume (output,cursor) batch@(Batch _ spatial extrusion pressure marker) = do
        let track = A.admittedTrack spatial
            startPosition = P.component transform channel (H.initialPosition track)
        if S.position cursor /= startPosition then Left (CrossingProblem S.DiscontinuousPosition) else pure ()
        (events,endCursor) <- case channel of
            P.Extruder -> do
                ready <- restUntil (at (pressureOrigin batch)) cursor
                (crossings,finished) <- first CrossingProblem
                    (EA.steps precision grid (S.index ready) (S.time ready) extrusion)
                attributed <- traverse (\crossing -> do
                    sources <- first AttributionProblem (E.attribute pressure (E.emittingPolynomial crossing))
                    pure (Crossing (Extrusion sources) (E.compiledCrossing crossing))) crossings
                pure (attributed,finished)
            _ -> do
                ready <- restUntil (at (spatialOrigin batch)) cursor
                (crossings,finished) <- first CrossingProblem
                    (A.steps channel precision grid (S.index ready) (S.time ready) spatial)
                pure ([Crossing (Spatial sources) crossing | H.Crossing sources crossing <- crossings],finished)
        finished <- restUntil (at (outputUntil batch)) endCursor
        let closing = maybe [] (\loc -> [Await (Located loc (S.time finished))]) marker
        pure (output <> Seq.fromList (events ++ closing),finished)
    restUntil target cursor
        | target < S.time cursor = Left ReversedPlacement
        | target == S.time cursor = Right cursor
        | otherwise = do
            phase <- first CrossingProblem (S.phase (Clock.elapsed target (S.time cursor))
                (millimetresPerSecond 0) (millimetresPerSecondSquared 0))
            pure (snd (S.advance precision phase cursor))
