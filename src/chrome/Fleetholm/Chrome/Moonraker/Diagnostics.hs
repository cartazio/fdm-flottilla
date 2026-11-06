{-# LANGUAGE OverloadedStrings #-}
-- Human-facing rendering at the compatibility boundary. Typed evidence remains
-- available to library clients. Author: Carter Schonwald
module Fleetholm.Chrome.Moonraker.Diagnostics (problem, notice, diagnostic) where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Diagnostic qualified as D
import Fleetholm.Host qualified as H
import Fleetholm.Host.Simulation.Controller qualified as C
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Prepare qualified as P
import Fleetholm.Motion.Extrusion qualified as E

at :: D.Span -> Text -> Text
at span' message = T.pack (D.sourceName (D.source span')) <> ":" <>
    T.pack (show (D.sourceLine (D.source span'))) <> ": " <> message
diagnostic :: D.Diagnostic -> Text
diagnostic value = at (D.diagnosticSpan value) (D.diagnosticMessage value)

problem :: C.Problem -> Text
problem C.Shutdown = "Controller is stopped; restart the nominal simulation to continue."
problem C.TimeWentBackwards = "Host clock moved backwards."
problem C.InterpolationFailure = "The nominal trajectory could not be sampled at the requested time."
problem (C.Rejected errors) = T.intercalate "\n" (map host (toList errors))
  where
    host (H.FrontendProblem value) = diagnostic value
    host (H.PlanningProblem (D.Located span' reason)) = at span' (planning reason)
    host (H.PathProblem (D.Located span' _)) = at span' "Could not lower the planned path."

planning :: Compile.Problem -> Text
planning (Compile.MachineFailure (M.OutsideBounds axis)) = "Move exceeds the configured " <> T.pack (show axis) <> " travel bounds."
planning (Compile.MachineFailure (M.MustReference axis)) = "Axis " <> T.pack (show axis) <> " must be referenced before moving."
planning (Compile.MachineFailure _) = "Move has invalid or unrepresentable machine coordinates."
planning (Compile.MotionFailure (P.ExtrusionProblem E.TooCold)) = "Extrusion is not permitted at the current temperature."
planning (Compile.MotionFailure (P.ExtrusionProblem E.ExcessiveFilamentTravel)) = "Move exceeds the configured filament travel limit."
planning (Compile.MotionFailure (P.ExtrusionProblem E.ExcessiveCrossSection)) = "Move exceeds the configured extrusion cross-section limit."
planning (Compile.MotionFailure _) = "Move could not satisfy the configured motion constraints."
planning (Compile.LookaheadFailure _) = "Could not extend the motion plan under the current constraints."
planning (Compile.EnvelopeFailure _) = "Could not reconcile the motion envelope with its boundary speeds."
planning (Compile.TimingFailure _) = "Could not assign a valid duration to the motion profile."
planning Compile.UnrepresentableTimeline = "Motion duration exceeds the representable planning timeline."

notice :: H.Notice -> Text
notice (H.FrontendNotice value) = diagnostic value
notice (H.PlanningNotice (D.Located span' (Compile.ExtrusionNotice E.SmallDepositException))) =
    at span' "Permitted a small deposit under the configured extrusion exception."
notice (H.PlanningNotice (D.Located span' (Compile.Reconciled _))) =
    at span' "Reduced planned speed to reconcile the acceleration envelope."
notice (H.PathNotice (D.Located span' _)) = at span' "Path lowering adjusted the nominal representation."
