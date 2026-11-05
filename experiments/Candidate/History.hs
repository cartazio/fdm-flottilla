-- Provisional trajectory publication and consumer-retention contract.
-- Author: Carter Schonwald
module Candidate.History
    ( PrintTime, at, printTime, Requirements, requirements, past, future
    , History, empty, publish, close, publishedUntil, retainedFrom, retentionBoundary
    , register, retire, cursor, Readiness (..), readiness, window, completeThrough, reclaim
    , Piece, begins, ends, payload, Batch, outputFrom, outputUntil, inputFrom, inputUntil, pieces
    , Problem (..)
    ) where

import Candidate.Mechanics
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq

-- Print timeline coordinates, not host monotonic times or device clock ticks.
-- Rational is the reference representation; epochs/clock conversion are external.
newtype PrintTime = PrintTime (Quantity Time Rational) deriving (Eq, Ord, Show)

printTime :: PrintTime -> Quantity Time Rational
printTime (PrintTime t) = t

at :: Quantity Time Rational -> PrintTime
at = PrintTime

shift :: Quantity Time Rational -> PrintTime -> PrintTime
shift dt (PrintTime t) = PrintTime (add t dt)

data Requirements = Requirements !(Quantity Time Rational) !(Quantity Time Rational) deriving (Eq, Show)

past, future :: Requirements -> Quantity Time Rational
past (Requirements p _) = p
future (Requirements _ f) = f

data Problem = NegativePast | NegativeFuture | NonPositiveDuration | ProducerClosed
    | DuplicateConsumer | UnknownConsumer
    | HistoryUnavailable !PrintTime !PrintTime
    | FutureUnavailable !PrintTime !PrintTime
    | CursorRegression !PrintTime !PrintTime
    deriving (Eq, Show)

validate :: [Problem] -> a -> Either (NonEmpty Problem) a
validate [] value = Right value
validate (p:ps) _ = Left (p :| ps)

requirements :: Quantity Time Rational -> Quantity Time Rational -> Either (NonEmpty Problem) Requirements
requirements p f = validate ([NegativePast | p < seconds 0] ++ [NegativeFuture | f < seconds 0]) (Requirements p f)

-- Contiguous half-open published intervals. Payloads keep their original piece
-- boundaries; a batch may reference only part of the first or last piece.
data Piece a = Piece !PrintTime !PrintTime a deriving (Eq, Show, Functor)

begins, ends :: Piece a -> PrintTime
begins (Piece t _ _) = t
ends (Piece _ t _) = t

payload :: Piece a -> a
payload (Piece _ _ value) = value

data Reader = Reader !Requirements !PrintTime deriving (Eq, Show)
data History key a = History
    { retainedBegin :: !PrintTime, publicationEnd :: !PrintTime
    , published :: !(Seq (Piece a)), consumers :: !(Map key Reader), closed :: !Bool }
    deriving (Eq, Show)

-- Ordinary accessors, not exported record labels: callers cannot record-update
-- a hidden representation past its validated publication/lifetime boundary.
retainedFrom, publishedUntil :: History key a -> PrintTime
retainedFrom = retainedBegin
publishedUntil = publicationEnd

empty :: PrintTime -> History key a
empty start = History start start Seq.empty Map.empty False

publish :: Quantity Time Rational -> a -> History key a -> Either (NonEmpty Problem) (History key a)
publish duration value history = validate faults $ history
    { publicationEnd = end, published = published history |> Piece start end value }
  where
    start = publishedUntil history
    end = shift duration start
    faults = [NonPositiveDuration | duration <= seconds 0] ++ [ProducerClosed | closed history]

-- Closure supplies no extrapolation. A caller wanting stationary exterior
-- support must publish it explicitly before closing.
close :: History key a -> History key a
close history = history { closed = True }

register :: Ord key => key -> Requirements -> PrintTime -> History key a -> Either (NonEmpty Problem) (History key a)
register key needs start history = validate faults $ history
    { consumers = Map.insert key (Reader needs start) (consumers history) }
  where
    earliest = shift (scale (-1) (past needs)) start
    faults = [DuplicateConsumer | Map.member key (consumers history)]
        ++ [HistoryUnavailable earliest (retainedFrom history) | earliest < retainedFrom history]
        ++ [FutureUnavailable start (publishedUntil history) | start > publishedUntil history]

reader :: Ord key => key -> History key a -> Either (NonEmpty Problem) Reader
reader key history = maybe (Left (UnknownConsumer :| [])) Right (Map.lookup key (consumers history))

-- Retiring a reader releases its data-retention claim. It is not cancellation of
-- submitted movement, device acknowledgement, or permission to stop a motor.
retire :: Ord key => key -> History key a -> Either (NonEmpty Problem) (History key a)
retire key history = do
    _ <- reader key history
    pure history { consumers = Map.delete key (consumers history) }

cursor :: Ord key => key -> History key a -> Maybe PrintTime
cursor key history = (\(Reader _ point) -> point) <$> Map.lookup key (consumers history)

-- Exhausted means no further positive output interval can be read with this
-- fixed support and closed publication. It is not device/job completion.
data Readiness = ReadyThrough !PrintTime | AwaitPublication | Exhausted deriving (Eq, Show)

readiness :: Ord key => key -> History key a -> Either (NonEmpty Problem) Readiness
readiness key history = do
    Reader needs point <- reader key history
    let latest = shift (scale (-1) (future needs)) (publishedUntil history)
    pure (if latest > point then ReadyThrough latest else if closed history then Exhausted else AwaitPublication)

bounds :: Reader -> PrintTime -> History key a -> Either (NonEmpty Problem) (PrintTime,PrintTime)
bounds (Reader needs point) target history
    | target == point = Right (point,point)
    | otherwise = validate faults (earliest,latest)
  where
    earliest = shift (scale (-1) (past needs)) point
    latest = shift (future needs) target
    faults = [CursorRegression point target | target < point]
        ++ [HistoryUnavailable earliest (retainedFrom history) | earliest < retainedFrom history]
        ++ [FutureUnavailable latest (publishedUntil history) | latest > publishedUntil history]

data Batch a = Batch !PrintTime !PrintTime !PrintTime !PrintTime [Piece a] deriving (Eq, Show, Functor)

outputFrom, outputUntil, inputFrom, inputUntil :: Batch a -> PrintTime
outputFrom (Batch t _ _ _ _) = t
outputUntil (Batch _ t _ _ _) = t
inputFrom (Batch _ _ t _ _) = t
inputUntil (Batch _ _ _ t _) = t

pieces :: Batch a -> [Piece a]
pieces (Batch _ _ _ _ contents) = contents

-- Request output [cursor,target). Every translated observation inside that
-- interval is covered. This does not claim a sample at the exclusive right end.
-- A read does not advance any consumer; failed computation may retry it.
window :: Ord key => key -> PrintTime -> History key a -> Either (NonEmpty Problem) (Batch a)
window key target history = do
    r@(Reader _ point) <- reader key history
    (lo,hi) <- bounds r target history
    let selected = if lo == hi then [] else toList $ Seq.takeWhileL ((< hi) . begins)
            (Seq.dropWhileL ((<= lo) . ends) (published history))
    pure (Batch point target lo hi selected)

-- Caller reports completed output, not merely a read request. This pure state
-- transition performs no output/IO and cannot establish device completion.
completeThrough :: Ord key => key -> PrintTime -> History key a -> Either (NonEmpty Problem) (History key a)
completeThrough key target history = do
    r@(Reader needs _) <- reader key history
    _ <- bounds r target history
    pure history { consumers = Map.insert key (Reader needs target) (consumers history) }

retentionBoundary :: History key a -> PrintTime
retentionBoundary history = minimum $ publishedUntil history :
    [shift (scale (-1) (past needs)) point | Reader needs point <- Map.elems (consumers history)]

-- Remove only whole pieces no remaining consumer can need. With no consumers,
-- all published data is reclaimable. Register intended readers before reclaiming.
-- This releases references from the returned store; old immutable stores and
-- returned batches can still retain payloads under ordinary Haskell GC.
reclaim :: History key a -> ([Piece a],History key a)
reclaim history =
    let boundary = retentionBoundary history
        (old,kept) = Seq.spanl ((<= boundary) . ends) (published history)
        newStart = case Seq.viewl kept of
            Seq.EmptyL -> publishedUntil history
            first Seq.:< _ -> begins first
    in (toList old,history { retainedBegin = newStart, published = kept })
