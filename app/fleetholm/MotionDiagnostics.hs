{-# LANGUAGE OverloadedStrings #-}
-- Human-readable observations; exact witnesses remain in the library values.
-- Author: Carter Schonwald
module MotionDiagnostics (notice, problem) where

import Data.Foldable (toList)
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Mechanics
import Fleetholm.Motion.Audit qualified as A
import Fleetholm.Motion.Pressure.Audit qualified as E
import Fleetholm.Motion.Schedule qualified as S

shown :: Show a => a -> Text
shown = T.pack . show
scalar :: Rational -> Text
scalar = shown . (fromRational :: Rational -> Double)
values :: Foldable f => (a -> Rational) -> f a -> Text
values encode = (\xs -> "[" <> T.intercalate ", " xs <> "]") . map (scalar . encode) . toList

exceeded :: Text -> Text -> (a -> Rational) -> a -> a -> Text
exceeded label unit encode cap actual = label <> " " <> scalar (encode actual) <> " " <> unit
    <> "; magnitude limit " <> scalar (encode cap) <> " " <> unit
    <> "; excess " <> scalar (abs (encode actual) - encode cap) <> " " <> unit

position :: Text -> Rational -> Rational -> Text
position relation cap actual = "position " <> scalar actual <> " mm " <> relation <> " " <> scalar cap <> " mm"

spatial :: Int -> A.Finding -> Text
spatial batch finding = "batch " <> shown batch <> ", spatial support t="
    <> scalar (inSeconds (A.observedAt finding)) <> " s: " <> case A.violation finding of
        A.BelowPosition axis cap witness -> shown axis <> " " <> position "below" (inMillimetres cap) (inMillimetres (A.value witness))
        A.AbovePosition axis cap witness -> shown axis <> " " <> position "above" (inMillimetres cap) (inMillimetres (A.value witness))
        A.SpeedExceeded axis cap witness -> exceeded (shown axis <> " velocity") "mm/s" inMillimetresPerSecond cap (A.value witness)
        A.AccelerationExceeded axis cap actual -> exceeded (shown axis <> " acceleration") "mm/s^2" inMillimetresPerSecondSquared cap actual
        A.SpatialSpeedExceeded cap _ actual -> "velocity " <> values inMillimetresPerSecond actual
            <> " mm/s exceeds magnitude limit " <> scalar (inMillimetresPerSecond cap) <> " mm/s"
        A.SpatialAccelerationExceeded cap actual -> "acceleration " <> values inMillimetresPerSecondSquared actual
            <> " mm/s^2 exceeds magnitude limit " <> scalar (inMillimetresPerSecondSquared cap) <> " mm/s^2"
        A.VelocityJump before after -> "velocity join " <> values inMillimetresPerSecond before
            <> " -> " <> values inMillimetresPerSecond after <> " mm/s"

extrusion :: Int -> E.Finding -> Text
extrusion batch finding = "batch " <> shown batch <> ", extrusion nominal t="
    <> scalar (inSeconds (E.observedAt finding)) <> " s: " <> case E.violation finding of
        E.BelowPosition cap actual -> position "below" (inMillimetres cap) (inMillimetres actual)
        E.AbovePosition cap actual -> position "above" (inMillimetres cap) (inMillimetres actual)
        E.SpeedExceeded cap actual -> exceeded "velocity" "mm/s" inMillimetresPerSecond cap actual
        E.AccelerationExceeded cap actual -> exceeded "acceleration" "mm/s^2" inMillimetresPerSecondSquared cap actual
        E.VelocityJump before after -> "velocity join " <> scalar (inMillimetresPerSecond before)
            <> " -> " <> scalar (inMillimetresPerSecond after) <> " mm/s"

notice :: S.Notice -> Text
notice (S.SpatialNotice batch finding) = spatial batch finding
notice (S.ExtrusionNotice batch finding) = extrusion batch finding

problem :: S.Problem -> Text
problem (S.SpatialProblem batch finding) = spatial batch finding
problem (S.ExtrusionProblem batch finding) = extrusion batch finding
problem (S.ShapingProblem batch reason) = "batch " <> shown batch <> ": shaping: " <> shown reason
problem (S.PressureProblem batch reason) = "batch " <> shown batch <> ": pressure preparation: " <> shown reason
problem (S.MisplacedExtrusionConstraint _) = "extrusion constraints belong to pressure admission, not spatial admission"
