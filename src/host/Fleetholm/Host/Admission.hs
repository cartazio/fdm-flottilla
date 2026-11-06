-- Provisional joint frontend/planner acceptance; no device effects.
-- Author: Carter Schonwald
module Fleetholm.Host.Admission
    ( Session, begin, snapshot, capture, restore, command, program, release ) where

import Data.Bifunctor (first)
import Data.Void (Void)
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host (Report (..), Notice (..), Problem (..))
import Fleetholm.IR qualified as IR
import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Window qualified as W

-- Both sessions describe the same accepted endpoint. Constructors and separate
-- replacement of either component are hidden. The initial frontend is at the
-- machine origin; physical reference/permission remain inputs to Settings.
data Session = Session !G.Session !C.Session

begin :: C.Settings -> Session
begin settings = Session G.initial (C.begin settings IR.origin)

-- This is admitted frontend state, not execution progress or measured position.
snapshot :: Session -> G.Snapshot
snapshot (Session frontend _) = G.snapshot frontend

capture :: Session -> G.SavedState
capture (Session frontend _) = G.capture frontend

-- Restoring modal state is tentative until the generated return motion also
-- passes admission. A saved frontend value grants no machine permissions.
restore :: D.Span -> G.RestoreMotion -> G.SavedState -> Session
    -> Report ([D.Located C.Event],Session)
restore span' policy saved = interpret (G.restore span' policy saved)

command :: G.Command -> Session -> Report ([D.Located C.Event],Session)
command input = program (IR.Program
    [D.Located (G.commandSpan input) (IR.Embedded (G.Block [input]))])

-- One tentative admission transaction. Native moves and embedded source share
-- the existing frontend embedding contract. A block may generate multiple
-- moves/barriers; its events and both updated states escape only on success.
-- Call command for per-command acceptance, program for deliberate block scope.
-- Earlier returned events are not rolled back by a later rejection.
program :: IR.Program G.Block -> Session -> Report ([D.Located C.Event],Session)
program input = interpret (G.lower input)

-- Keep this bridge private: the entry points above own the correspondence
-- between each frontend state change and all of its emitted motion.
interpret :: G.GCode (IR.Program Void) -> Session -> Report ([D.Located C.Event],Session)
interpret action (Session frontend planner) = case G.run frontend action of
    D.Report warnings result -> case result of
        Left errors -> Report (map FrontendNotice warnings) (Left (fmap FrontendProblem errors))
        Right (lowered,nextFrontend) ->
            let Report notices planned = compile nextFrontend planner (C.emitProgram lowered)
            in Report (map FrontendNotice warnings ++ notices) planned

-- Scheduling policy is independent of source packetization. This changes the
-- planned prefix but leaves the accepted frontend state unchanged.
release :: W.FlushMode -> Session -> Report ([D.Located C.Event],Session)
release mode (Session frontend planner) = compile frontend planner (C.release mode)

compile :: G.Session -> C.Session -> C.Compile () -> Report ([D.Located C.Event],Session)
compile frontend planner action = case C.resume planner action of
    C.Compilation notices result -> Report (map PlanningNotice notices)
        (first (fmap PlanningProblem) (finish <$> result))
  where
    finish ((),events,next) = (events,Session frontend next)
