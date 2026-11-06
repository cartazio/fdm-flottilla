-- Clocked nominal execution for development clients. No MCU or plant model.
-- Author: Carter Schonwald
module Fleetholm.Host.Simulation.Controller
    ( Controller, Report (..), Problem (..), begin, offer, flush, advance, stop
    , admitted, position, deadline, halted ) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty)
import Data.Sequence (Seq, ViewL (..))
import Data.Sequence qualified as Seq
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Admission qualified as A
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics
import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Window qualified as W

type Instant = Clock.Instant Clock.Host
data Timed = Timed !Instant !Instant !C.Event
data Controller = Controller
    { session :: !A.Session, queue :: !(Seq Timed), observed :: !Instant
    , position :: !IR.Position, deadline :: !Instant, halted :: !Bool }
data Problem = TimeWentBackwards | Shutdown | InterpolationFailure
    | Rejected !(NonEmpty Host.Problem) deriving (Eq, Show)
data Report a = Report [Host.Notice] (Either Problem a) deriving (Functor)

begin :: C.Settings -> Instant -> Controller
begin settings now = Controller (A.begin settings) Seq.empty now IR.origin now False

admitted :: Controller -> G.Snapshot
admitted = A.snapshot . session

-- Packet boundaries do not change the compiler's lookahead. The development
-- service explicitly flushes after an interactive script. Nothing here claims
-- that a published command or an accepted endpoint has already executed.
offer :: G.Command -> Controller -> Report Controller
offer command state = accept state (A.command command (session state))

flush :: Controller -> Report Controller
flush state = accept state (A.release W.Drain (session state))

accept :: Controller -> Host.Report ([D.Located C.Event],A.Session) -> Report Controller
accept state _ | halted state = Report [] (Left Shutdown)
accept state (Host.Report warnings result) = Report warnings $
    first Rejected (attach <$> result)
  where
    attach (events,next) = enqueue (map D.locatedValue events) state {session=next}

-- Each drained batch begins at rest. Preserve its internal print-time offsets,
-- but place it after both the previous batch and the most recent observation.
-- Exact rational host coordinates preserve Double encodings, not physical truth.
enqueue :: [C.Event] -> Controller -> Controller
enqueue [] state = state
enqueue events@(firstEvent:rest) state = state
    {queue=queue state <> timed, deadline=finish}
  where
    origin = max (observed state) (deadline state)
    firstOffset = start firstEvent
    place coordinate = Clock.after (difference coordinate firstOffset) origin
    timed = Seq.fromList [Timed (place (start e)) (place (end e)) e | e <- events]
    finish = place (foldl' (\_ e -> end e) (end firstEvent) rest)

offset :: C.PrintOffset -> Quantity Time Rational
offset = encoded . C.offsetTime
-- Only compiler-produced (validated finite) times reach this private function.
encoded :: Quantity Time Double -> Quantity Time Rational
encoded = seconds . toRational . inSeconds
start, end :: C.Event -> Quantity Time Rational
start (C.Motion m) = offset (C.startsAt m)
start (C.Hold t _) = offset t
start (C.AwaitCompletion t) = offset t
end (C.Motion m) = offset (C.endsAt m)
end (C.Hold t duration) = add (offset t) (encoded duration)
end (C.AwaitCompletion t) = offset t

advance :: Instant -> Controller -> Either Problem Controller
advance now state
    | now < observed state = Left TimeWentBackwards
    | otherwise = consume state {observed=now}
  where
    consume current = case Seq.viewl (queue current) of
        EmptyL -> Right current
        Timed begins finishes event :< rest
            | now >= finishes -> consume current {queue=rest, position=endpoint event (position current)}
            | now < begins -> Right current
            | otherwise -> case event of
                C.Motion move -> case approximate (Clock.elapsed now begins) >>= C.samplePosition move of
                    Nothing -> Left InterpolationFailure
                    Just point -> Right current {position=point}
                _ -> Right current
    endpoint (C.Motion move) _ = C.endsAtPosition move
    endpoint _ old = old

-- This is an instantaneous stop of the nominal simulation, not a physical
-- braking manoeuvre. Restart requires constructing a new development controller.
stop :: Instant -> Controller -> Either Problem Controller
stop now state = do
    current <- advance now state
    pure current {queue=Seq.empty, deadline=now, halted=True}
