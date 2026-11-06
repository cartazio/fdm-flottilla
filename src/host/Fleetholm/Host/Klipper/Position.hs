{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE BangPatterns #-}
-- Provisional reconciliation of firmware counters with compiled step indices.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Position
    ( Expected, expect, Problem (..), reconcile, reconcileReading ) where

import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word8)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as C
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Klipper.Search qualified as Search
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Runtime.Klipper.Query qualified as Query

data Problem = CounterDomain !Integer !Integer | MissingCounter !Word8
    | ObservationBeforeAnchor !(C.Instant C.Host) !(C.Instant C.Host)
    | OutsideTrace !Integer !Integer !Integer deriving (Eq,Show)

type role Expected nominal nominal
data Expected actuator device = Expected !(Image.Binding actuator device)
    !(Query.Sample (Codec.Position actuator device))
    !(Steps.StepIndex actuator) !(Steps.StepIndex actuator) !(Steps.StepIndex actuator)
    deriving (Eq,Show)

-- Caller assertion: the idle counter sample corresponds to this program's
-- starting step index, with no intervening motion, foreign producer or MCU reset.
-- The sample is an observation; this correspondence is not a physical reference.
-- Every run is monotone in step index, so its endpoints suffice to bound ALL
-- prefixes, including excursions in programs that return to their starting index.
expect :: Image.Binding actuator device -> Host.Output dimension source actuator device
    -> Query.Sample (Codec.Position actuator device) -> Either (NonEmpty Problem) (Expected actuator device)
expect binding output before
    | rawLower <= negate bias || rawUpper >= bias = Left (CounterDomain rawLower rawUpper :| [])
    | otherwise = Right (Expected binding before (Steps.stepIndex initial)
        (Steps.stepIndex (initial+lower)) (Steps.stepIndex (initial+upper)))
  where
    (net,lower,upper) = foldl' advance (0,0,0) (Host.events output)
    advance state (Host.Await _) = state
    advance (!total,!lo,!hi) (Host.Run run) =
        let next = total + direction (Compression.direction run) * toInteger (Compression.pulseCount (Compression.command run))
        in (next,min lo next,max hi next)
    direction Steps.Forward = 1
    direction Steps.Backward = -1
    initial = Steps.stepCount (Steps.index (Host.finalCursor output)) - net
    raw = toInteger (Codec.positionCount (Query.reading before))
    a = raw + orientation binding * lower
    b = raw + orientation binding * upper
    rawLower = min a b
    rawUpper = max a b
    -- Pinned stepper.c uses a biased position and its high bit for direction.
    -- Restrict to the strict interior where both direction encodings agree;
    -- this is a representation contract, not a plausible machine travel range.
    bias = 1073741824

orientation :: Image.Binding actuator device -> Integer
orientation binding = case Image.bindingDirection binding of Image.Normal -> 1; Image.Reversed -> -1

-- Object lookup preserves the association erased for heterogeneous publication.
-- A missing readback stays missing, including after a later motor's query fails.
reconcile :: Expected actuator device -> Search.Counters device
    -> Either (NonEmpty Problem) (Query.Sample (Steps.StepIndex actuator))
reconcile expected@(Expected binding _ _ _ _) counters =
    case Search.counter (Image.objectId binding) counters of
        Nothing -> Left (MissingCounter (Command.objectIdValue (Image.objectId binding)) :| [])
        Just sample -> resolve expected sample

reconcileReading :: Expected actuator device -> Query.Sample (Codec.Position actuator device)
    -> Either (NonEmpty Problem) (Query.Sample (Steps.StepIndex actuator))
reconcileReading expected = resolve expected . fmap Codec.positionCount

-- Integer subtraction precedes direction correction: negating an Int32 would
-- overflow at its minimum. No nearest-wrap guess or contact-time inference is
-- made. Several prefixes may visit the same index; the result cannot identify
-- which prefix ran. It is a commanded index, not a measured actuator coordinate.
resolve :: Expected actuator device -> Query.Sample Int32
    -> Either (NonEmpty Problem) (Query.Sample (Steps.StepIndex actuator))
resolve (Expected binding before initial lower upper) after = case problems of
    [] -> Right (fmap (const candidate) after)
    problem:rest -> Left (problem :| rest)
  where
    delta = toInteger (Query.reading after) - toInteger (Codec.positionCount (Query.reading before))
    candidate = Steps.stepIndex (Steps.stepCount initial + orientation binding * delta)
    problems = [ObservationBeforeAnchor (Query.receivedAt before) (Query.issuedAt after)
               | Query.issuedAt after < Query.receivedAt before]
        ++ [OutsideTrace (Steps.stepCount candidate) (Steps.stepCount lower) (Steps.stepCount upper)
           | candidate < lower || candidate > upper]
