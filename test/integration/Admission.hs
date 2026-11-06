{-# LANGUAGE OverloadedStrings #-}
-- Joint frontend/planner acceptance for a persistent library client.
-- Author: Carter Schonwald
module Admission (run) where

import Control.Monad (foldM, unless)
import Data.Text (Text)
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Admission qualified as A
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.IR qualified as IR
import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Motion.Window qualified as W

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
success :: Host.Report a -> IO a
success (Host.Report _ result) = right result

command :: Text -> IO G.Command
command input = case G.parseBlock "admission.gcode" input of
    D.Report [] (Right (G.Block [value])) -> pure value
    _ -> fail "expected exactly one fixture command"

accept :: A.Session -> Text -> IO ([D.Located C.Event],A.Session)
accept session input = command input >>= \value -> success (A.command value session)

run :: IO ()
run = do
    profile <- right Sim.cartesian
    let initial = A.begin (Sim.planner profile)
    (firstEvents,accepted) <- accept initial "G1 X10 F600"
    check "input acceptance retains an open planning tail" (null firstEvents)
    (_,relative) <- accept accepted "G91"
    outside <- command "G1 X300 Q7"
    check "machine rejection retains frontend warnings without exposing a new session" $
        case A.command outside relative of
            Host.Report [Host.FrontendNotice warning] (Left errors) ->
                D.diagnosticCode warning == "unused-word"
                && any (\case
                    Host.PlanningProblem (D.Located _ problem) ->
                        problem == C.MachineFailure (Machine.OutsideBounds Machine.X)
                    _ -> False) errors
            _ -> False
    (_,continued) <- accept relative "G1 X2"
    (events,drained) <- success (A.release W.Drain continued)
    let moves = [move | D.Located _ (C.Motion move) <- events]
    check "relative input continues from the last jointly accepted frontend position"
        (G.machinePosition (A.snapshot drained) == IR.XYZE 12 0 0 0)
    check "planner also continues from that accepted position"
        (map (IR.coordinates . C.startsFrom) moves == [IR.XYZE 0 0 0 0,IR.XYZE 10 0 0 0]
            && map (IR.coordinates . C.endsAtPosition) moves == [IR.XYZE 10 0 0 0,IR.XYZE 12 0 0 0])

    -- Native motion shares the accepted coordinate while preserving G-code mode.
    target <- maybe (fail "native position") pure (IR.position (IR.XYZE 20 0 0 0))
    feed <- maybe (fail "native feed") pure (IR.feedRate 10)
    let loc = D.Span (D.Source "native.hs" 1) 1 2
        native = IR.Program [D.Located loc (IR.Move (IR.Motion target feed))]
    (_,mixed) <- success (A.program native drained)
    (_,afterNative) <- accept mixed "G1 X3"
    (mixedEvents,settled) <- success (A.release W.Drain afterNative)
    check "native IR and relative G-code share one admitted coordinate"
        (G.machinePosition (A.snapshot settled) == IR.XYZE 23 0 0 0
            && [IR.coordinates (C.endsAtPosition move) | D.Located _ (C.Motion move) <- mixedEvents]
                == [IR.XYZE 20 0 0 0,IR.XYZE 23 0 0 0])

    -- An atomic embedded block can tentatively flush and alter saved/modal state.
    -- None of those effects escape if a later move in that same block is rejected.
    let D.Report _ parsed = G.parseBlock "atomic.gcode"
            "G90\nG1 X30\nM400\nSAVE_GCODE_STATE NAME=bad\nG1 X236"
    block <- right parsed
    check "atomic mixed input exposes no partially released events" $
        case A.program (IR.Program [D.Located loc (IR.Embedded block)]) settled of
            Host.Report _ (Left _) -> True
            _ -> False
    restore <- command "RESTORE_GCODE_STATE NAME=bad"
    check "failed atomic input does not install saved frontend state" $
        case A.command restore settled of
            Host.Report _ (Left _) -> True
            _ -> False
    (_,afterFailure) <- accept settled "G1 X1"
    (lastEvents,_) <- accept afterFailure "M400"
    check "failed atomic input does not change the prior relative mode or planner origin"
        ([IR.coordinates (C.startsFrom move) | D.Located _ (C.Motion move) <- lastEvents] == [IR.XYZE 23 0 0 0]
            && [IR.coordinates (C.endsAtPosition move) | D.Located _ (C.Motion move) <- lastEvents] == [IR.XYZE 24 0 0 0])
    check "completion barrier remains ordered after the released motion" $
        case reverse (map D.locatedValue lastEvents) of
            C.AwaitCompletion _:C.Motion _:[] -> True
            _ -> False

    -- The ordinary client pumps lazily between separately admitted commands.
    (published,streamed) <- foldM pump ([],initial)
        ["G1 X10 F600","G1 X20","G1 X30","G1 X40","G1 X50"]
    check "joint admission can release a prefix before a source barrier" (not (null published))
    (tailEvents,_) <- success (A.release W.Drain streamed)
    check "the persistent host adapter emits each accepted move exactly once"
        (length [() | D.Located _ (C.Motion _) <- published ++ tailEvents] == 5)

    (_,savedAtTen) <- accept initial "G1 X10 F600"
    (_,beforeJog) <- success (A.release W.Drain savedAtTen)
    let bookmark = A.capture beforeJog
    (_,jogged) <- accept beforeJog "G1 X20"
    (_,afterJog) <- success (A.release W.Drain jogged)
    speed <- maybe (fail "restore speed") pure (IR.feedRate 5)
    (_,resumed) <- success (A.restore loc (G.ReturnToSaved (Just speed)) bookmark afterJog)
    (returnEvents,_) <- success (A.release W.Drain resumed)
    check "value restoration enters both frontend and planner through joint admission"
        (G.machinePosition (A.snapshot resumed) == IR.XYZE 10 0 0 0
        && [(IR.coordinates (C.startsFrom move),IR.coordinates (C.endsAtPosition move))
           | D.Located _ (C.Motion move) <- returnEvents] == [(IR.XYZE 20 0 0 0,IR.XYZE 10 0 0 0)])
    outsideState <- case G.run G.initial (G.interpretText "foreign-machine" "G1 X300") of
        D.Report _ (Right (_,frontend)) -> pure (G.capture frontend)
        _ -> fail "foreign frontend fixture"
    check "a saved value is not authority to bypass this machine's admission" $
        case A.restore loc (G.ReturnToSaved Nothing) outsideState afterJog of
            Host.Report _ (Left _) -> True
            _ -> False
    check "rejected return leaves the previous joint session available"
        (G.machinePosition (A.snapshot afterJog) == IR.XYZE 20 0 0 0)
    putStrLn "host admission: joint state commit, retained rejection, native/G-code interleaving, atomic embedded failure, ordered barriers and lazy release passed"
  where
    pump (earlier,session) input = do
        (accepted,next) <- accept session input
        (released,pumped) <- success (A.release W.Lazy next)
        pure (earlier ++ accepted ++ released,pumped)
