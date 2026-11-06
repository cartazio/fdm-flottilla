-- Provisional whole-block interpretation with source-aligned state boundaries.
-- Author: Carter Schonwald
module Fleetholm.GCode.Analysis
    ( Analysis, Step, analyze, entry, exit, steps, program, command, emitted, after ) where

import Data.Sequence (Seq, ViewR (..), (|>))
import Data.Sequence qualified as Seq
import Data.Void (Void)
import Fleetholm.Diagnostic (Report (..))
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.IR qualified as IR

-- This is a concrete frontend denotation under an explicit entry session.
-- It owns no machine permissions, planner state, publication or execution.
-- Keeping each complete session preserves named saves as well as modal fields;
-- immutable maps share structure between boundaries. The dense representation
-- is a candidate for inspection/replay, not a selected storage policy for jobs.
data Analysis = Analysis !G.Session !(Seq Step) deriving (Eq, Show)
data Step = Step !G.Command !(IR.Program Void) !G.Session deriving (Eq, Show)

entry :: Analysis -> G.Session
entry (Analysis state _) = state
steps :: Analysis -> Seq Step
steps (Analysis _ trace) = trace
exit :: Analysis -> G.Session
exit (Analysis state trace) = case Seq.viewr trace of
    EmptyR -> state
    _ :> step -> after step
program :: Analysis -> IR.Program Void
program = foldr ((<>) . emitted) mempty . steps

command :: Step -> G.Command
command (Step source _ _) = source
emitted :: Step -> IR.Program Void
emitted (Step _ output _) = output
after :: Step -> G.Session
after (Step _ _ state) = state

-- Erasing the boundaries yields ordinary whole-block interpretation, including
-- diagnostic order. A failed dependent interpretation returns no analysis;
-- warnings survive. Independent source validation remains prepareBlock's job.
-- Replaying a suffix from its recorded boundary reproduces that suffix's IR and
-- final session. None of these frontend states asserts physical execution.
analyze :: G.Session -> G.Block -> Report Analysis
analyze initial (G.Block commands) = go initial Seq.empty Seq.empty commands
  where
    go _ !trace !warnings [] = Report (foldr (:) [] warnings) (Right (Analysis initial trace))
    go state !trace !warnings (source:rest) =
        case G.run state (G.interpretBlock (G.Block [source])) of
            Report notices result ->
                let warnings' = warnings <> Seq.fromList notices
                in case result of
                    Left problems -> Report (foldr (:) [] warnings') (Left problems)
                    Right (output,next) -> go next (trace |> Step source output next) warnings' rest
