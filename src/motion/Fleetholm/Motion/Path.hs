{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Provisional floating-profile to exact-polynomial boundary.
-- Author: Carter Schonwald
module Fleetholm.Motion.Path
    ( Mode (..), Report (..), Notice (..), Problem (..), lower
    , Track, events, initialPosition, finalPosition, duration, Event (..)
    , Phase, phase, phaseDuration, phaseVelocity, phaseAcceleration, startsFrom, endsAtPosition, sample
    , Channel (..), component, StepEvent (..), steps
    , Batch, splitAtBarriers, batchOffset, batchTrack, batchBarrier
    ) where

import Fleetholm.Clock qualified as K
import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Pressure.Advance qualified as Pressure
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Motion.Trajectory qualified as T
import Fleetholm.Vector (Vector3 (..))
import Control.Monad (foldM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, get, gets, modify', runStateT)
import Control.Monad.Trans.Writer.Strict (Writer, runWriter, tell)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Fleetholm.Diagnostic (Located (..), Span)
import Fleetholm.IR qualified as IR

type TimeQ = Quantity Time Rational
type Position = IR.XYZE (Quantity Length Rational)
type Velocity = IR.XYZE (Quantity Speed Rational)
type AccelerationQ = IR.XYZE (Quantity Acceleration Rational)

data Mode = IntegrateCoefficients | EndpointKnots deriving (Eq, Show)
data Problem = NonFinite | NonPositivePhase | NonPositiveProgress
    | InconsistentTimeline | InconsistentPosition | MissingEndpoint
    deriving (Eq, Show)
data Notice = EndpointResidual !Position | TimelineResidual !TimeQ
    | DurationChange !TimeQ | VelocityChange !Velocity | AccelerationChange !AccelerationQ
    deriving (Eq, Show)
data Report a = Report [Located Notice] (Either (NonEmpty (Located Problem)) a)
    deriving (Show, Functor)

-- Local polynomial time is a duration, never a host timestamp or MCU tick.
-- The constructor is private: every phase has positive duration.
data Phase = Phase !TimeQ !Position !Velocity !AccelerationQ deriving (Eq, Show)

phase :: TimeQ -> Position -> Velocity -> AccelerationQ -> Either Problem Phase
phase dt p v a | dt > seconds 0 = Right (Phase dt p v a)
               | otherwise = Left NonPositivePhase

phaseVelocity :: Phase -> Velocity
phaseVelocity (Phase _ _ v _) = v
phaseAcceleration :: Phase -> AccelerationQ
phaseAcceleration (Phase _ _ _ a) = a
data Event = Travel !Phase !Pressure.Participation | Hold !TimeQ | Barrier !TimeQ deriving (Eq, Show)
data Track = Track !Position !Position !TimeQ [Located Event] deriving (Eq, Show)

events :: Track -> [Located Event]
events (Track _ _ _ es) = es
initialPosition, finalPosition :: Track -> Position
initialPosition (Track p _ _ _) = p
finalPosition (Track _ p _ _) = p
duration :: Track -> TimeQ
duration (Track _ _ t _) = t

-- A batch has a local timeline and at most one closing barrier. Consecutive
-- barriers and a trailing empty batch are retained; no elapsed time is invented.
data Batch = Batch !TimeQ !Track !(Maybe Span) deriving (Eq, Show)
batchOffset :: Batch -> TimeQ
batchOffset (Batch t _ _) = t
batchTrack :: Batch -> Track
batchTrack (Batch _ track _) = track
batchBarrier :: Batch -> Maybe Span
batchBarrier (Batch _ _ barrier) = barrier

splitAtBarriers :: Track -> NonEmpty Batch
splitAtBarriers track = split (seconds 0) (initialPosition track) (events track)
  where
    split start pos remaining =
        let (local,boundary) = prefix remaining
            (dt,end) = foldl' advance (seconds 0,pos) local
            batch marker = Batch start (Track pos end dt local) marker
        in case boundary of
            Nothing -> batch Nothing :| []
            Just (loc,rest) -> batch (Just loc) :| toList (split (add start dt) end rest)
    prefix [] = ([],Nothing)
    prefix (Located loc (Barrier _):rest) = ([],Just (loc,rest))
    prefix (event:rest) = let (es,boundary) = prefix rest in (event:es,boundary)
    advance (time,pos) (Located _ event) = case event of
        Travel p _ -> (add time (phaseDuration p),endsAtPosition p)
        Hold dt -> (add time dt,pos)
        Barrier _ -> (time,pos)

phaseDuration :: Phase -> TimeQ
phaseDuration (Phase dt _ _ _) = dt
startsFrom :: Phase -> Position
startsFrom (Phase _ p _ _) = p
endsAtPosition :: Phase -> Position
endsAtPosition p = evaluate p (phaseDuration p)
evaluate :: Phase -> TimeQ -> Position
evaluate (Phase _ p v a) t = add <$> p <*> (acceleratedDistance <$> v <*> a <*> pure t)
sample :: Phase -> TimeQ -> Maybe Position
sample p t | t >= seconds 0 && t <= phaseDuration p = Just (evaluate p t)
           | otherwise = Nothing

data State = State { cursor :: !Position, elapsed :: !TimeQ, output :: !(Seq (Located Event)) }
newtype Lower a = Lower
    (StateT State (ExceptT (NonEmpty (Located Problem)) (Writer (Seq (Located Notice)))) a)
    deriving newtype (Functor, Applicative, Monad)

require :: Span -> Problem -> Bool -> Lower ()
require loc problem ok = unless ok (Lower (lift (throwE (Located loc problem :| []))))
exact :: Span -> Quantity d Double -> Lower (Quantity d Rational)
exact loc value = case exactEncoding value of
    Just x -> pure x
    Nothing -> Lower (lift (throwE (Located loc NonFinite :| [])))
notice :: Span -> Notice -> Lower ()
notice loc value = Lower (lift (lift (tell (Seq.singleton (Located loc value)))))
append :: Span -> Event -> Lower ()
append loc event = Lower (modify' (\s -> s { output = output s |> Located loc event }))
delta4 :: Num a => IR.XYZE (Quantity d a) -> IR.XYZE (Quantity d a) -> IR.XYZE (Quantity d a)
delta4 a b = difference <$> a <*> b
nonzero :: (Num a, Eq a) => IR.XYZE (Quantity d a) -> Bool
nonzero = any (\x -> x /= scale 0 x)

-- IR.Position is already finite by construction. This conversion preserves
-- each encoded coordinate individually, before any subtraction.
point :: IR.Position -> Position
point p = millimetres . toRational <$> IR.coordinates p

-- Warnings survive a failed dependent lowering; output remains tentative.
-- Exact arithmetic is a reference denotation, not a production scalar decision.
lower :: Mode -> C.Trace -> Report Track
lower mode trace = Report (toList warnings) (finish <$> result)
  where
    start = case [C.startsFrom m | Located _ (C.Motion m) <- C.events trace] of
        p:_ -> point p
        [] -> point (C.finalPosition trace)
    Lower action = mapM_ (lowerEvent mode) (C.events trace)
    (result,warnings) = runWriter (runExceptT (runStateT action (State start (seconds 0) Seq.empty)))
    finish (_,s) = Track start (cursor s) (elapsed s) (toList (output s))

anchor :: Mode -> Span -> C.PrintOffset -> Lower ()
anchor mode loc offset = when (mode == EndpointKnots) $ do
    expected <- exact loc (C.offsetTime offset)
    actual <- Lower (gets elapsed)
    require loc InconsistentTimeline (expected == actual)

lowerEvent :: Mode -> Located C.Event -> Lower ()
lowerEvent mode (Located loc event) = case event of
    C.Motion motion -> do
        anchor mode loc (C.startsAt motion)
        current <- Lower (gets cursor)
        when (mode == EndpointKnots) (require loc InconsistentPosition (current == point (C.startsFrom motion)))
        raw <- traverse readPhase (T.phases (C.profile motion))
        factors <- traverse scalar (C.direction motion)
        chosen <- case mode of
            IntegrateCoefficients -> pure [(dt,scale <$> factors <*> pure v,scale <$> factors <*> pure a) | (dt,v,a) <- raw]
            EndpointKnots -> knots motion factors raw
        let participation = if E.pressureAdvanceEligible (C.extrusionAdmission motion) then Pressure.Eligible else Pressure.Ineligible
        mapM_ (emitPhase participation) chosen
        s <- Lower get
        let residual = delta4 (cursor s) (point (C.endsAtPosition motion))
        when (nonzero residual) (notice loc (EndpointResidual residual))
        expected <- exact loc (C.offsetTime (C.endsAt motion))
        when (elapsed s /= expected) (notice loc (TimelineResidual (difference (elapsed s) expected)))
    C.Hold offset dt -> do
        anchor mode loc offset
        requested <- exact loc dt
        chosen <- case mode of
            IntegrateCoefficients -> pure requested
            EndpointKnots -> do
                start <- exact loc (C.offsetTime offset)
                end <- exact loc (add (C.offsetTime offset) dt)
                pure (difference end start)
        require loc InconsistentTimeline (chosen >= seconds 0)
        when (chosen /= requested) (notice loc (DurationChange (difference chosen requested)))
        append loc (Hold chosen)
        Lower (modify' (\s -> s { elapsed = add (elapsed s) chosen }))
        expected <- exact loc (add (C.offsetTime offset) dt)
        actual <- Lower (gets elapsed)
        when (actual /= expected) (notice loc (TimelineResidual (difference actual expected)))
    C.AwaitCompletion offset -> do
        anchor mode loc offset
        t <- Lower (gets elapsed)
        append loc (Barrier t)
  where
    scalar x = do
        require loc NonFinite (not (isNaN x || isInfinite x))
        pure (toRational x)
    readPhase p = do
        dt <- exact loc (T.phaseDuration p)
        v <- exact loc (T.phaseStartSpeed p)
        a <- exact loc (T.phaseAcceleration p)
        require loc NonPositivePhase (dt > seconds 0)
        pure (dt,v,a)
    emitPhase participation (dt,v,a) = do
        require loc NonPositivePhase (dt > seconds 0)
        s <- Lower get
        let p = Phase dt (cursor s) v a
        append loc (Travel p participation)
        Lower (modify' (\q -> q { cursor = endsAtPosition p, elapsed = add (elapsed q) dt }))
    knots motion factors raw = do
        endSpeed <- case T.sample (C.profile motion) (T.totalTime (C.profile motion)) of
            Nothing -> Lower (lift (throwE (Located loc MissingEndpoint :| [])))
            Just value -> exact loc (T.pathSpeed value)
        let next = drop 1 [v | (_,v,_) <- raw] ++ [endSpeed]
            intervals = zip raw next
            total = foldr add (seconds 0) [dt | (dt,_,_) <- raw]
            progress = foldr add (millimetres 0)
                [travelDistance (scale (1/2) (add v w)) dt | ((dt,v,_),w) <- intervals]
        require loc NonPositiveProgress (total > seconds 0 && progress > millimetres 0)
        begin <- exact loc (C.offsetTime (C.startsAt motion))
        end <- exact loc (C.offsetTime (C.endsAt motion))
        let wanted = difference end begin
        require loc InconsistentTimeline (wanted > seconds 0)
        let alpha = ratio wanted total
            projection = (`ratio` progress) <$> delta4 (point (C.endsAtPosition motion)) (point (C.startsFrom motion))
        traverse (adjust alpha projection factors) intervals
    adjust alpha projection factors ((dt,v,a),w) = do
        let dt' = scale alpha dt
            aKnot = millimetresPerSecondSquared (inMillimetresPerSecond (difference w v) / inSeconds dt)
            v' = (\r -> scale (r/alpha) v) <$> projection
            a' = (\r -> scale (r/(alpha*alpha)) aKnot) <$> projection
            dv = delta4 v' (scale <$> factors <*> pure v)
            da = delta4 a' (scale <$> factors <*> pure a)
        when (dt' /= dt) (notice loc (DurationChange (difference dt' dt)))
        when (nonzero dv) (notice loc (VelocityChange dv))
        when (nonzero da) (notice loc (AccelerationChange da))
        pure (dt',v',a')

data Channel = MotorA | MotorB | MotorZ | Extruder deriving (Eq, Show)
data StepEvent actuator = Cross !(S.Crossing Length actuator) | Await !(K.Instant K.Print)
    deriving (Eq, Show)

component :: M.Transform -> Channel -> IR.XYZE (Quantity d Rational) -> Quantity d Rational
component transform channel (IR.XYZE x y z e) = case channel of
    MotorA -> a
    MotorB -> b
    MotorZ -> c
    Extruder -> e
  where Vector3 a b c = M.actuatorComponents transform (Vector3 x y z)

-- Single-channel reference lowering. Coordinates are transformed before grid
-- crossings. The caller supplies the print-clock origin and initial step cell.
-- No input shaping, pressure advance, pulse filtering or hardware I/O here.
steps :: M.Transform -> Channel -> S.Precision -> S.Grid Length actuator -> S.StepIndex actuator
    -> K.Instant K.Print -> Track
    -> Either S.Problem ([Located (StepEvent actuator)], S.Cursor Length actuator)
steps transform channel precision grid initial origin track = do
    first <- S.start grid initial origin (project (initialPosition track))
    (es,lastCursor) <- foldM advance (Seq.empty,first) (events track)
    pure (toList es,lastCursor)
  where
    project :: IR.XYZE (Quantity d Rational) -> Quantity d Rational
    project = component transform channel
    advance (es,current) (Located loc event) = case event of
        Barrier _ -> pure (es |> Located loc (Await (S.time current)),current)
        Hold dt | dt == seconds 0 -> pure (es,current)
                | otherwise -> push loc es current dt (millimetresPerSecond 0) (millimetresPerSecondSquared 0)
        Travel (Phase dt _ v a) _ -> push loc es current dt (project v) (project a)
    push loc es current dt v a = do
        stepPhase <- S.phase dt v a
        let (crossings,next) = S.advance precision stepPhase current
        pure (es <> Seq.fromList (Located loc . Cross <$> crossings),next)
