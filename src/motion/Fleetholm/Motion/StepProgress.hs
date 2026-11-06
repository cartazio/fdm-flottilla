{-# LANGUAGE RoleAnnotations #-}
-- Earliest execution prefix consistent with ordered commanded-index observations.
-- Author: Carter Schonwald
module Fleetholm.Motion.StepProgress
    ( Progress, start, append, observe, minimumPulses, enteredRuns, Problem (..) ) where

import Data.Sequence (Seq,ViewL (..),(|>))
import Data.Sequence qualified as Seq
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Steps qualified as S

-- The retained cursor is a lower bound on execution, not the actual execution
-- cursor. Active holds the positive remainder of a run already credited as
-- entered; queued runs have not yet earned that credit. Retired prefixes are not
-- retained. Neither pulse ordinals nor entered-run ordinals are motor positions.
type role Progress nominal nominal
data Progress actuator device = Progress !(S.StepIndex actuator) !Integer !Integer
    !(Maybe (S.Direction,Int)) !(Seq (S.Direction,Int)) deriving (Eq,Show)

data Problem actuator = Unreachable !(S.StepIndex actuator) deriving (Eq,Show)

start :: S.StepIndex actuator -> Progress actuator device
start initial = Progress initial 0 0 Nothing Seq.empty

minimumPulses, enteredRuns :: Progress actuator device -> Integer
minimumPulses (Progress _ pulses _ _ _) = pulses
enteredRuns (Progress _ _ entered _ _) = entered

-- Register each original command once, in execution order; replay is not a new
-- run. The registered prefix must be dispatched before an observation uses it.
-- Reset/re-reference, foreign producers or a new motion epoch require a new
-- correspondence. This operation records language structure, not dispatch proof.
-- After an abort discards queued commands, establish a new trace rather than
-- appending a new batch behind the abandoned suffix.
append :: K.Chunk actuator device source -> Progress actuator device -> Progress actuator device
append chunk (Progress current pulses entered active queued) =
    Progress current pulses entered active (queued |> (K.direction chunk,K.pulseCount (K.command chunk)))

-- Observations must be ordered, mapped to this same index origin and produced
-- by a prefix of this command stream. No timestamp or interrupt-delay model is
-- used. An unchanged index may mean no progress, even after an out-and-back move.
-- A failure leaves the caller's input state available; no progress is inferred.
observe :: S.StepIndex actuator -> Progress actuator device -> Either (Problem actuator) (Progress actuator device)
observe target = seek
  where
    seek state@(Progress current pulses entered active queued)
        | target == current = Right state
        | otherwise = case active of
            Just (direction,count) -> advance direction count entered queued
            Nothing -> case Seq.viewl queued of
                EmptyL -> Left (Unreachable target)
                (direction,count) :< rest -> advance direction count (entered+1) rest
      where
        advance direction count credited rest =
            let sign = case direction of S.Forward -> 1; S.Backward -> -1
                distance = sign * (S.stepCount target-S.stepCount current)
                taken = if distance > 0 && distance <= toInteger count then fromInteger distance else count
                next = S.stepIndex (S.stepCount current+sign*toInteger taken)
                remaining = if taken == count then Nothing else Just (direction,count-taken)
            in seek (Progress next (pulses+toInteger taken) credited remaining rest)
