{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Provisional persistent compiler with a finite-program adapter. Author: Carter Schonwald
-- Emits a relative print timeline; it performs no runtime or device effects.
module Fleetholm.Motion.Compile
    ( SettingsSpec (..), Settings, SettingsProblem (..), settings, specification, configuredMachine
    , Compile, Session, begin, resume, release, run, position, emit, emitProgram, Compilation (..), Problem (..), Notice (..)
    , Trace, events, finalPosition, duration, Event (..), Scheduled
    , PrintOffset, offsetTime, startsAt, endsAt, startsFrom, endsAtPosition, direction, profile, extrusionAdmission, samplePosition
    ) where

import Fleetholm.Motion.Envelope qualified as Envelope
import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Junction qualified as J
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Prepare qualified as M
import Fleetholm.Motion.Trajectory qualified as T
import Fleetholm.Motion.Window qualified as W
import Control.Monad (when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.Reader (ReaderT, ask, runReaderT)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', runStateT)
import Control.Monad.Trans.Writer.Strict (Writer, runWriter, tell)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Void (Void, absurd)
import Fleetholm.Diagnostic (Located (..), Span)
import Fleetholm.IR qualified as IR

data SettingsSpec = SettingsSpec
    { maximumSpatialSpeed :: !(Quantity Speed Double)
    , spatialAcceleration :: !(Quantity Acceleration Double)
    , junctionDeviation :: !(Quantity Length Double)
    , minimumCruiseRatio :: !Double
    , extruderPolicy :: !E.Policy, extrusionPermission :: !E.Permission
    , machineModel :: !Machine.Machine, referenceKnowledge :: !Machine.Knowledge }
    deriving (Eq, Show)
newtype Settings = Settings SettingsSpec deriving (Eq, Show)

-- Read-only projection of the validated configuration for library clients.
specification :: Settings -> SettingsSpec
specification (Settings spec) = spec

configuredMachine :: Settings -> Machine.Machine
configuredMachine (Settings spec) = machineModel spec
data SettingsProblem = InvalidMaximumSpeed | InvalidAcceleration | InvalidDeviation | InvalidCruiseRatio
    deriving (Eq, Show)

settings :: SettingsSpec -> Either (NonEmpty SettingsProblem) Settings
settings spec = case faults of
    p:ps -> Left (p :| ps)
    [] -> Right (Settings spec)
  where
    positive x = finite x && x > 0
    v = inMillimetresPerSecond (maximumSpatialSpeed spec)
    a = inMillimetresPerSecondSquared (spatialAcceleration spec)
    jd = inMillimetres (junctionDeviation spec)
    r = minimumCruiseRatio spec
    faults = [InvalidMaximumSpeed | not (positive v)] ++ [InvalidAcceleration | not (positive a)]
        ++ [InvalidDeviation | not (finite jd && jd >= 0)]
        ++ [InvalidCruiseRatio | not (finite r && r >= 0 && r < 1)]

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

-- A relative print-timeline offset, distinct from a host clock or MCU tick.
newtype PrintOffset = PrintOffset (Quantity Time Double) deriving (Eq, Ord, Show)

offsetTime :: PrintOffset -> Quantity Time Double
offsetTime (PrintOffset t) = t

data Scheduled = Scheduled !PrintOffset !PrintOffset !IR.Position !IR.Position !(IR.XYZE Double) !T.Timed !E.Admission
    deriving Show

startsAt, endsAt :: Scheduled -> PrintOffset
startsAt (Scheduled t _ _ _ _ _ _) = t
endsAt (Scheduled _ t _ _ _ _ _) = t

startsFrom, endsAtPosition :: Scheduled -> IR.Position
startsFrom (Scheduled _ _ p _ _ _ _) = p
endsAtPosition (Scheduled _ _ _ p _ _ _) = p

direction :: Scheduled -> IR.XYZE Double
direction (Scheduled _ _ _ _ d _ _) = d

profile :: Scheduled -> T.Timed
profile (Scheduled _ _ _ _ _ p _) = p

extrusionAdmission :: Scheduled -> E.Admission
extrusionAdmission (Scheduled _ _ _ _ _ _ admission) = admission

data Event = Motion !Scheduled | Hold !PrintOffset !(Quantity Time Double) | AwaitCompletion !PrintOffset
    deriving Show
data Trace = Trace [Located Event] !IR.Position !(Quantity Time Double) deriving Show

events :: Trace -> [Located Event]
events (Trace es _ _) = es

finalPosition :: Trace -> IR.Position
finalPosition (Trace _ p _) = p

duration :: Trace -> Quantity Time Double
duration (Trace _ _ t) = t

data Problem = MotionFailure M.Problem | MachineFailure Machine.Problem | LookaheadFailure W.AnalysisProblem
    | EnvelopeFailure Envelope.Problem | TimingFailure T.TimingProblem | UnrepresentableTimeline
    deriving (Eq, Show)
data Notice = ExtrusionNotice E.Notice | Reconciled Envelope.Reductions deriving (Eq, Show)
data Compilation a = Compilation [Located Notice] (Either (NonEmpty (Located Problem)) a)
    deriving (Show, Functor)

data Pending = Pending !Span !IR.Position !IR.Position !M.Joined
data State = State
    { cursor :: !IR.Position, pending :: !(Seq Pending), output :: !(Seq (Located Event)), clock :: !PrintOffset
    , committedSpeed :: !(Quantity SquaredSpeed Rational) }

-- Settings and the unresolved tail travel together. Historical output belongs
-- to the consumer; each successful resume clears this session's output buffer.
data Session = Session !Settings !State

newtype Compile a = Compile
    { unCompile :: StateT State (ReaderT Settings (ExceptT (NonEmpty (Located Problem)) (Writer (Seq (Located Notice))))) a }
    deriving newtype (Functor, Applicative, Monad)

begin :: Settings -> IR.Position -> Session
begin config start = Session config (State start Seq.empty Seq.empty (PrintOffset (seconds 0))
    (squareMillimetresPerSquareSecond 0))

-- Input chunk boundaries do not drain motion. On failure no new state or events
-- escape; the caller retains its input session. This is pure planning, not a
-- rollback of output previously returned by another successful resume.
resume :: Session -> Compile a -> Compilation (a,[Located Event],Session)
resume (Session config initial) action =
    let (result,notices) = runWriter (runExceptT (runReaderT (runStateT (unCompile action) initial) config))
        unpack (value,s) = (value,toList (output s),Session config s {output=Seq.empty})
    in Compilation (toList notices) (unpack <$> result)

-- The finite adapter deliberately closes the remaining batch at rest.
run :: Settings -> IR.Position -> Compile a -> Compilation (a,Trace)
run config start action =
    let unpack (value,events',Session _ s) = (value,Trace events' (cursor s) (offsetTime (clock s)))
    in unpack <$> resume (begin config start) (action <* release W.Drain)

position :: Compile IR.Position
position = Compile (gets cursor)

require :: Span -> (e -> Problem) -> Either (NonEmpty e) a -> Compile a
require loc convert result = Compile $ either
    (lift . lift . throwE . fmap (Located loc . convert)) pure result

requireOne :: Span -> (e -> Problem) -> Either e a -> Compile a
requireOne loc convert = require loc convert . either (Left . (:| [])) Right

-- These independent admission checks accumulate before dependent limiting/joining.
both :: Either (NonEmpty e) a -> Either (NonEmpty e) b -> Either (NonEmpty e) (a,b)
both (Left a) (Left b) = Left (a <> b)
both (Left a) _ = Left a
both _ (Left b) = Left b
both (Right a) (Right b) = Right (a,b)

notice :: Span -> Notice -> Compile ()
notice loc value = Compile (lift (lift (lift (tell (Seq.singleton (Located loc value))))))

appendEvent :: Span -> Event -> Compile ()
appendEvent loc event = Compile (modify' (\s -> s { output = output s |> Located loc event }))

advance :: Span -> Quantity Time Double -> Compile (PrintOffset,PrintOffset)
advance loc interval = do
    start <- Compile (gets clock)
    let end = PrintOffset (add (offsetTime start) interval)
        dt = inSeconds interval
        t = inSeconds (offsetTime end)
        valid = finite dt && dt >= 0 && finite t && end >= start && (dt == 0 || end > start)
    _ <- requireOne loc id (if valid then Right () else Left UnrepresentableTimeline)
    Compile (modify' (\s -> s { clock = end }))
    pure (start,end)

emitProgram :: IR.Program Void -> Compile ()
emitProgram (IR.Program nodes) = mapM_ emit nodes

emit :: Located (IR.Node Void) -> Compile ()
emit (Located loc node) = case node of
    IR.Move motion -> enqueue loc motion
    IR.Dwell delay -> do
        release W.Drain
        let interval = seconds (IR.seconds delay)
        (start,_) <- advance loc interval
        appendEvent loc (Hold start interval)
    IR.Barrier -> do
        release W.Drain
        point <- Compile (gets clock)
        appendEvent loc (AwaitCompletion point)
    IR.Embedded impossible -> absurd impossible

enqueue :: Span -> IR.Motion -> Compile ()
enqueue loc motion = do
    Settings config <- Compile (lift ask)
    s <- Compile get
    let end = IR.target motion
        deltas@(IR.XYZE dx dy dz de) = (-) <$> IR.coordinates end <*> IR.coordinates (cursor s)
        requested = millimetresPerSecond (IR.millimetersPerSecond (IR.speed motion))
        amount = E.FilamentTravel (millimetres de)
        request = if dx == 0 && dy == 0 && dz == 0
            then M.FilamentRequest requested (scale (1-minimumCruiseRatio config) (spatialAcceleration config)) amount
            else M.SpatialRequest (J.Spec (millimetres <$> J.Vector3 dx dy dz)
                (min requested (maximumSpatialSpeed config)) (spatialAcceleration config)
                (junctionDeviation config) (minimumCruiseRatio config)) amount
    when (any (/= 0) deltas) $ do
        let M.Assessment notices result = M.prepare (extruderPolicy config) (extrusionPermission config) request
            toolPosition pos = let IR.XYZE x y z _ = IR.coordinates pos
                               in Machine.ToolPosition (millimetres <$> J.Vector3 x y z)
            admission = Machine.admit (machineModel config) (referenceKnowledge config)
                (toolPosition (cursor s)) (toolPosition end)
        mapM_ (notice loc . ExtrusionNotice) notices
        (prepared,limits) <- require loc id (both (first (fmap MotionFailure) result) (first (fmap MachineFailure) admission))
        case prepared of
            Nothing -> pure ()
            Just unbounded -> do
                movement <- case limits of
                    Nothing -> pure unbounded
                    Just (Machine.Limits velocity acceleration) -> require loc MotionFailure (M.limitPrepared velocity acceleration unbounded)
                let previous = case Seq.viewr (pending s) of
                        Seq.EmptyR -> Nothing
                        _ Seq.:> Pending _ _ _ joined -> Just joined
                joined <- require loc MotionFailure (M.join (extruderPolicy config) previous movement)
                Compile (modify' (\current -> current { pending = pending current |> Pending loc (cursor s) end joined }))
    Compile (modify' (\s' -> s' { cursor = end }))

-- Lazy selection retains the unresolved suffix and its precomputed joining
-- constraints. Reconciliation fixes the actual exit of already released work;
-- it cannot reduce that boundary to repair a later proposal. Failure is explicit.
release :: W.FlushMode -> Compile ()
release mode = do
    queued <- Compile (gets pending)
    case NE.nonEmpty (toList queued) of
        Nothing -> pure ()
        Just inputs@(Pending firstLocation _ _ _ :| _) -> do
            -- Batch failures carry the first source location in the batch;
            -- they do not claim that this statement alone caused the failure.
            let item p@(Pending _ _ _ joined) = (p,M.constraintsOf joined)
            selected <- requireOne firstLocation LookaheadFailure (W.select mode (map item (NE.toList inputs)))
            let choices = W.released selected
            exactInputs <- traverse exact choices
            case NE.nonEmpty exactInputs of
                Nothing -> pure ()
                Just nonempty -> do
                    entry <- Compile (gets committedSpeed)
                    let exit = case mode of
                            W.Drain -> Just (squareMillimetresPerSquareSecond 0)
                            W.Lazy -> Nothing
                    envelope <- require firstLocation EnvelopeFailure (Envelope.reconcile
                        (Envelope.Anchors (Just entry) exit) nonempty)
                    mapM_ schedule (zip choices (NE.toList (Envelope.resolved envelope)))
                    Compile (modify' (\s -> s {committedSpeed=Envelope.exitSquared (NE.last (Envelope.resolved envelope))}))
            Compile (modify' (\s -> s { pending = Seq.fromList (map fst (W.retained selected)) }))
  where
    bound = squareMillimetresPerSquareSecond . toRational . inSquareMillimetresPerSquareSecond
    exact choice =
        let Pending loc _ _ joined = W.payload choice
            movement = M.preparedOf joined
        in require loc EnvelopeFailure (Envelope.segment
            (millimetres (toRational (inMillimetres (M.pathLength movement))))
            (millimetresPerSecondSquared (toRational (inMillimetresPerSecondSquared (M.pathAcceleration movement))))
            (bound (W.entrySquared choice)) (bound (W.peakSquared choice)) (bound (W.exitSquared choice)))
    schedule (choice,resolution) = do
        let Pending loc start end joined = W.payload choice
            reductions = Envelope.reductions resolution
            zero = squareMillimetresPerSquareSecond 0
            unchanged = Envelope.Reductions zero zero zero
        when (reductions /= unchanged) (notice loc (Reconciled reductions))
        timed <- requireOne loc TimingFailure (T.timePlan (Envelope.trajectory resolution))
        (starts,finish) <- advance loc (T.totalTime timed)
        let distance = inMillimetres (M.pathLength (M.preparedOf joined))
            deltas = (-) <$> IR.coordinates end <*> IR.coordinates start
            axes = (* (1/distance)) <$> deltas
        appendEvent loc (Motion (Scheduled starts finish start end axes timed (M.extrusionOf (M.preparedOf joined))))

-- Local-time projection of a scalar profile into the requested XYZE segment.
-- Source endpoints are explicit observations; interior samples are affine.
samplePosition :: Scheduled -> Quantity Time Double -> Maybe IR.Position
samplePosition move local = do
    point <- T.sample (profile move) local
    if local == seconds 0 then Just (startsFrom move)
    else if local == T.totalTime (profile move) then Just (endsAtPosition move)
    else IR.position ((+) <$> IR.coordinates (startsFrom move)
            <*> ((* inMillimetres (T.pathDistance point)) <$> direction move))
