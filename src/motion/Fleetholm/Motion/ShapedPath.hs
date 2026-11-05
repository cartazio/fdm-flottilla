-- Finite convolution compiled into continuous quadratic pieces.
-- Author: Carter Schonwald
-- Exact reference implementation; policies and APIs await design approval.
module Fleetholm.Motion.ShapedPath
    ( Policy (..), Problem (..), shape, Track, events, pieces, markers, placements
    , initialPosition, finalPosition, duration, Event (..)
    , Piece, begins, polynomial, contributions, Contribution (..), Source (..)
    , Marker, Meaning (..), meaning, markerSource, nominalTime, outputTime
    , Placement (..), StepEvent (..), steps
    ) where

import Fleetholm.Clock qualified as K
import Fleetholm.Motion.InputShaper qualified as I
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Vector (Vector3 (..))
import Control.Monad (foldM)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Fleetholm.Diagnostic (Located (..), Span)
import Fleetholm.IR qualified as IR

type TimeQ = Quantity Time Rational
type Position = IR.XYZE (Quantity Length Rational)
type Velocity = IR.XYZE (Quantity Speed Rational)
type AccelerationQ = IR.XYZE (Quantity Acceleration Rational)

data Policy = ContinuousAnnotations | DrainAtBarriers deriving (Eq, Show)
data Problem = InvalidPhase P.Problem | MissingSourceInterval | EmptyContributions deriving (Eq, Show)
data Source = RestBefore !TimeQ | SourceInterval !Span | RestAfter !TimeQ deriving (Eq, Show)
-- Offset is the convolution sampling offset; weights are Cartesian XYZE.
-- Zero-weight coordinates do not contribute. E has the identity kernel.
data Contribution = Contribution !Source !TimeQ !(IR.XYZE Rational) deriving (Eq, Show)
data Piece = Piece !TimeQ !P.Phase !(NonEmpty Contribution) deriving (Eq, Show)
data Meaning = NominalBoundary | DrainedBoundary deriving (Eq, Show)
data Marker = Marker !Meaning !Span !TimeQ !TimeQ deriving (Eq, Show)
data Event = Segment !Piece | Mark !Marker deriving (Eq, Show)

-- Evidence returned by the compiler, not a mutable handle into a Track.
-- A nominal time t in this batch maps to outputFrom + leadTime + (t-sourceFrom).
-- outputUntil includes the complete trailing support.
data Placement = Placement
    { sourceFrom :: !TimeQ, sourceUntil :: !TimeQ
    , outputFrom :: !TimeQ, outputUntil :: !TimeQ
    , leadTime :: !TimeQ, tailTime :: !TimeQ }
    deriving (Eq, Show)
data Track = Track !Position !Position !TimeQ [Event] [Placement] deriving (Eq, Show)

events :: Track -> [Event]
events (Track _ _ _ es _) = es
pieces :: Track -> [Piece]
pieces track = [p | Segment p <- events track]
markers :: Track -> [Marker]
markers track = [m | Mark m <- events track]
placements :: Track -> [Placement]
placements (Track _ _ _ _ ps) = ps
initialPosition, finalPosition :: Track -> Position
initialPosition (Track p _ _ _ _) = p
finalPosition (Track _ p _ _ _) = p
duration :: Track -> TimeQ
duration (Track _ _ dt _ _) = dt
begins :: Piece -> TimeQ
begins (Piece t _ _) = t
polynomial :: Piece -> P.Phase
polynomial (Piece _ p _) = p
contributions :: Piece -> NonEmpty Contribution
contributions (Piece _ _ cs) = cs
meaning :: Marker -> Meaning
meaning (Marker m _ _ _) = m
markerSource :: Marker -> Span
markerSource (Marker _ loc _ _) = loc
nominalTime, outputTime :: Marker -> TimeQ
nominalTime (Marker _ _ t _) = t
outputTime (Marker _ _ _ t) = t

data Input = Input !TimeQ !TimeQ !Position !Position [Located P.Event] !(Maybe Span)

eventDuration :: P.Event -> TimeQ
eventDuration (P.Travel p _) = P.phaseDuration p
eventDuration (P.Hold dt) = dt
eventDuration (P.Barrier _) = seconds 0
endPosition :: Position -> [Located P.Event] -> Position
endPosition = foldl' (\p (Located _ event) -> case event of P.Travel q _ -> P.endsAtPosition q; _ -> p)

inputs :: Policy -> P.Track -> [Input]
inputs ContinuousAnnotations track =
    [Input (seconds 0) (P.duration track) (P.initialPosition track) (P.finalPosition track) (P.events track) Nothing]
inputs DrainAtBarriers track = split (seconds 0) (P.initialPosition track) (P.events track)
  where
    split start pos remaining =
        let (batch,rest) = break isBarrier remaining
            dt = foldr add (seconds 0) (eventDuration . locatedValue <$> batch)
            end = add start dt
            lastPos = endPosition pos batch
        in case rest of
            [] -> [Input start dt pos lastPos batch Nothing]
            Located loc _:following -> Input start dt pos lastPos batch (Just loc) : split end lastPos following
    isBarrier (Located _ (P.Barrier _)) = True
    isBarrier _ = False

-- A common offset table retains independent axis weights; kinematics comes later.
impulseTable :: Vector3 I.Kernel -> [(TimeQ,IR.XYZE Rational)]
impulseTable (Vector3 x y z) = Map.toAscList (Map.filter (any (/= 0)) combined)
  where
    combined = Map.fromListWith (\a b -> (+) <$> a <*> b)
        ([(t,IR.XYZE w 0 0 0) | (t,w) <- I.impulses x]
        ++ [(t,IR.XYZE 0 w 0 0) | (t,w) <- I.impulses y]
        ++ [(t,IR.XYZE 0 0 w 0) | (t,w) <- I.impulses z]
        ++ [(seconds 0,IR.XYZE 0 0 0 1)])

type Index = Map TimeQ (Span,P.Phase)
indexInput :: Input -> Either Problem Index
indexInput (Input _ _ start _ es _) = third <$> foldM insert (seconds 0,start,Map.empty) es
  where
    third (_,_,x) = x
    insert (t,p,index) (Located loc event) = case event of
        P.Barrier _ -> Right (t,p,index)
        P.Hold dt | dt == seconds 0 -> Right (t,p,index)
                  | otherwise -> do
                    phase <- first InvalidPhase (P.phase dt p (pure (millimetresPerSecond 0)) (pure (millimetresPerSecondSquared 0)))
                    Right (add t dt,p,Map.insert t (loc,phase) index)
        P.Travel phase _ -> Right (add t (P.phaseDuration phase),P.endsAtPosition phase,Map.insert t (loc,phase) index)

data Jet = Jet !Position !Velocity !AccelerationQ
zeroJet :: Jet
zeroJet = Jet (pure (millimetres 0)) (pure (millimetresPerSecond 0)) (pure (millimetresPerSecondSquared 0))
plusJet :: Jet -> Jet -> Jet
plusJet (Jet p v a) (Jet q w b) = Jet (add <$> p <*> q) (add <$> v <*> w) (add <$> a <*> b)
weightJet :: IR.XYZE Rational -> Jet -> Jet
weightJet weights (Jet p v a) = Jet (scale <$> weights <*> p) (scale <$> weights <*> v) (scale <$> weights <*> a)

-- Right-hand polynomial at a knot. Rest extension is explicit and local to a
-- batch; it does not assert that an external publication history contains data.
sourceJet :: Input -> Index -> TimeQ -> Either Problem (Jet,Source)
sourceJet (Input start dt firstPos lastPos _ _) index time
    | time < seconds 0 = Right (rest firstPos,RestBefore start)
    | time >= dt = Right (rest lastPos,RestAfter (add start dt))
    | otherwise = case Map.lookupLE time index of
        Nothing -> Left MissingSourceInterval
        Just (at,(loc,phase)) -> case P.sample phase (difference time at) of
            Nothing -> Left MissingSourceInterval
            Just p -> Right (Jet p (advanceSpeed <$> P.phaseVelocity phase <*> P.phaseAcceleration phase
                <*> pure (difference time at)) (P.phaseAcceleration phase),SourceInterval loc)
  where rest p = Jet p (pure (millimetresPerSecond 0)) (pure (millimetresPerSecondSquared 0))

shapedJet :: Input -> Index -> [(TimeQ,IR.XYZE Rational)] -> TimeQ
    -> Either Problem (Jet,NonEmpty Contribution)
shapedJet input index table time = do
    values <- traverse query table
    attribution <- maybe (Left EmptyContributions) Right (NE.nonEmpty (snd <$> values))
    pure (foldl' plusJet zeroJet (fst <$> values),attribution)
  where
    query (offset,weights) = do
        (jet,source) <- sourceJet input index (add time offset)
        pure (weightJet weights jet,Contribution source offset weights)

render :: Policy -> [(TimeQ,IR.XYZE Rational)] -> TimeQ -> Input -> Either Problem ([Event],Placement)
render policy table emittedStart input@(Input start dt _ _ es drain) = do
    index <- indexInput input
    built <- intervals index knots
    let finish = case drain of
            Nothing -> []
            Just loc -> [Mark (Marker DrainedBoundary loc (add start dt) emittedEnd)]
    pure (built ++ finish,Placement start (add start dt) emittedStart emittedEnd lead tailLength)
  where
    offsets = seconds 0 : map fst table
    lead = if dt == seconds 0 then seconds 0 else maximum offsets
    tailLength = if dt == seconds 0 then seconds 0 else scale (-1) (minimum offsets)
    low = scale (-1) lead
    high = add dt tailLength
    emittedEnd = add emittedStart (add lead high)
    physical time = add emittedStart (add lead time)
    annotated = case policy of
        DrainAtBarriers -> []
        ContinuousAnnotations -> [(difference t start,Marker NominalBoundary loc t (physical (difference t start))) |
            Located loc (P.Barrier t) <- es]
    sourceKnots = scanl add (seconds 0) (eventDuration . locatedValue <$> es)
    knots = Set.toAscList (Set.fromList ([low,high] ++ map fst annotated ++
        [t | boundary <- sourceKnots, (offset,_) <- table,
             let t = difference boundary offset, t >= low, t <= high]))
    at time = [Mark marker | (t,marker) <- annotated, t == time]
    intervals _ [] = Right []
    intervals _ [time] = Right (at time)
    intervals index (time:next:rest) = do
        (Jet p v a,attribution) <- shapedJet input index table time
        phase <- first InvalidPhase (P.phase (difference next time) p v a)
        following <- intervals index (next:rest)
        pure (at time ++ Segment (Piece (physical time) phase attribution) : following)

-- Continuous mode changes barriers into annotations. Drain mode rest-extends
-- each batch independently, pads support, and emits completion only after its
-- tail. Neither policy claims native wait_moves timing or machine admissibility.
shape :: Policy -> Vector3 I.Kernel -> P.Track -> Either Problem Track
shape policy kernels source = do
    (es,ps,lastTime) <- foldM append (Seq.empty,Seq.empty,seconds 0) (inputs policy source)
    pure (Track (P.initialPosition source) (P.finalPosition source) lastTime (toList es) (toList ps))
  where
    table = impulseTable kernels
    append (es,ps,time) input = do
        (batch,placement) <- render policy table time input
        pure (es <> Seq.fromList batch,ps Seq.|> placement,outputUntil placement)

data StepEvent actuator = Crossing !(NonEmpty Contribution) !(S.Crossing actuator) | Boundary !Marker
    deriving (Eq, Show)

-- origin is the beginning of emitted output. The placement table locates the
-- nominal program within it. Boundary markers retain their nominal/drained kind.
steps :: M.Transform -> P.Channel -> S.Precision -> S.Grid actuator -> S.StepIndex actuator
    -> K.Instant K.Print -> Track -> Either S.Problem ([StepEvent actuator],S.Cursor actuator)
steps transform channel precision grid initial origin track = do
    firstCursor <- S.start grid initial origin (project (initialPosition track))
    (result,lastCursor) <- foldM advance (Seq.empty,firstCursor) (events track)
    pure (toList result,lastCursor)
  where
    project :: IR.XYZE (Quantity d Rational) -> Quantity d Rational
    project = P.component transform channel
    advance (es,current) event = case event of
        Mark marker -> Right (es Seq.|> Boundary marker,current)
        Segment piece -> do
            let p = polynomial piece
            phase <- S.phase (P.phaseDuration p) (project (P.phaseVelocity p)) (project (P.phaseAcceleration p))
            let (crossings,next) = S.advance precision phase current
            pure (es <> Seq.fromList (Crossing (contributions piece) <$> crossings),next)
