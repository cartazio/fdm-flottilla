{-# LANGUAGE OverloadedStrings #-}
-- Klipper motion configuration chrome around the typed machine model.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration (Motion, motion, machine, maximumSpeed, maximumAcceleration, linearPitch) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Config.Klipper qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Number qualified as Number
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Vector (Vector3 (..))

data Motion = Motion
    { machine :: !M.Machine
    , maximumSpeed :: !(Quantity Speed Double)
    , maximumAcceleration :: !(Quantity Acceleration Double) } deriving (Eq, Show)

-- Only the motion-limit slice is consumed. Other raw sections/options remain
-- in Document for their own elaborators. This establishes neither configured
-- pins nor homing/thermal knowledge, and does not select an extrusion policy.
motion :: C.Document -> Report Motion
motion document = case runValidation raw of
    Report warnings (Left problems) -> Report warnings (Left problems)
    Report _ (Right (kinematics,v,a,zv,za,ranges)) -> case runValidation
        ((,,) <$> traverse checkRange ranges <*> vertical "max_z_velocity" v zv <*> vertical "max_z_accel" a za) of
            Report warnings (Left problems) -> Report warnings (Left problems)
            Report _ (Right (bounds,zSpeed,zAcceleration)) -> case M.machine kinematics bounds
                (millimetresPerSecond zSpeed) (millimetresPerSecondSquared zAcceleration) of
                    Right model -> Report [] (Right (Motion model (millimetresPerSecond v) (millimetresPerSecondSquared a)))
                    Left problems -> Report [] (Left (fmap (\p -> Diagnostic Error (at "printer") "invalid-machine" (T.pack (show p))) problems))
  where
    at s = fromMaybe (C.origin document) (C.section s document)
    fieldAt s k = maybe (at s) location (C.option s k document)
    missing :: Text -> Text -> Validate a
    missing s k = failure (at s) "missing-option" ("required option [" <> s <> "] " <> k)
    number s k predicate fallback = case C.option s k document of
        Nothing -> case fallback of
            Just value -> pure value
            Nothing -> missing s k
        Just (Located loc text) -> case Number.decimal text of
            Just value | not (isNaN value || isInfinite value) && predicate value -> pure value
            _ -> failure loc "invalid-number" ("invalid value for [" <> s <> "] " <> k)
    optional s k = case C.option s k document of
        Nothing -> pure Nothing
        Just _ -> Just <$> number s k (> 0) Nothing
    transform = case C.option "printer" "kinematics" document of
        Nothing -> missing "printer" "kinematics"
        Just (Located loc value) -> case value of
            "cartesian" -> pure M.Cartesian
            "corexy" -> pure M.CoreXY
            _ -> failure loc "unsupported-kinematics" "motion elaboration currently supports cartesian and corexy"
    range s = (s,,) <$> number s "position_min" (const True) (Just 0)
                    <*> number s "position_max" (const True) Nothing
    raw = (,,,,,) <$> transform <*> number "printer" "max_velocity" (> 0) Nothing
        <*> number "printer" "max_accel" (> 0) Nothing
        <*> optional "printer" "max_z_velocity" <*> optional "printer" "max_z_accel"
        <*> (Vector3 <$> range "stepper_x" <*> range "stepper_y" <*> range "stepper_z")
    vertical key bound value = case value of
        Nothing -> pure bound
        Just x | x <= bound -> pure x
               | otherwise -> failure (fieldAt "printer" key) "vertical-limit" (key <> " exceeds the corresponding printer limit")
    checkRange (s,lo,hi)
        | lo >= hi = failure (fieldAt s "position_max") "invalid-range" "position_max must exceed position_min"
        | otherwise = case M.interval (millimetres lo) (millimetres hi) of
            Right bounds -> pure bounds
            Left (problem :| _) -> failure (fieldAt s "position_max") "invalid-range" (T.pack (show problem))

-- Nominal linear coordinate per emitted microstep. Gearing is a product of
-- positive dimensionless ratios; direction inversion belongs to the pin/driver
-- adapter. This reads neither grid origin nor a measured actuator position.
linearPitch :: Text -> C.Document -> Report (Steps.Pitch Length)
linearPitch name document = case runValidation values of
    Report warnings (Left problems) -> Report warnings (Left problems)
    Report _ (Right (rotation,microsteps,fullSteps,gearing)) ->
        case Steps.pitch (millimetres (rotation / (fromInteger (microsteps*fullSteps) * gearing))) of
            Right pitch -> Report [] (Right pitch)
            Left problem -> Report [] (Left (Diagnostic Error at "invalid-pitch" (T.pack (show problem)) :| []))
  where
    at = fromMaybe (C.origin document) (C.section name document)
    missing :: Text -> Validate a
    missing key = failure at "missing-option" ("required option [" <> name <> "] " <> key)
    count key fallback predicate = case C.option name key document of
        Nothing -> maybe (missing key) pure fallback
        Just (Located loc text) -> case Number.integer text of
            Just value | predicate value -> pure value
            _ -> failure loc "invalid-step-count" ("invalid " <> key)
    distance = case C.option name "rotation_distance" document of
        Nothing -> missing "rotation_distance"
        Just (Located loc text) -> case Number.rational text of
            Just value | value > 0 -> pure value
            _ -> failure loc "invalid-rotation-distance" "rotation_distance must be a positive decimal distance"
    gears = case C.option name "gear_ratio" document of
        Nothing -> pure 1
        Just (Located loc text) -> product <$> traverse (pair loc)
            (filter (not . T.null) (map T.strip (T.splitOn "," text)))
    pair loc text = case map (Number.rational . T.strip) (T.splitOn ":" text) of
        [Just numerator,Just denominator] | numerator > 0 && denominator > 0 -> pure (numerator/denominator)
        _ -> failure loc "invalid-gearing" ("expected a pair of positive gear quantities: " <> text)
    values = (,,,) <$> distance <*> count "microsteps" Nothing (> 0)
        <*> count "full_steps_per_rotation" (Just 200) (\n -> n > 0 && n `mod` 4 == 0) <*> gears
