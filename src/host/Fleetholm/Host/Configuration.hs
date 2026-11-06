{-# LANGUAGE OverloadedStrings #-}
-- Klipper motion configuration chrome around the typed machine model.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration
    ( Motion, motion, machine, maximumSpeed, maximumAcceleration, linearPitch, extrusion
    , junctionDeviation, minimumCruiseRatio
    , Pressure, pressure, pressureAdvance, pressureWindow, pressureMode
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Config.Klipper qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Number qualified as Number
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.Pressure.Advance qualified as PA
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Vector (Vector3 (..))

data Motion = Motion
    { machine :: !M.Machine
    , maximumSpeed :: !(Quantity Speed Double)
    , maximumAcceleration :: !(Quantity Acceleration Double)
    , junctionDeviation :: !(Quantity Length Double)
    , minimumCruiseRatio :: !Double } deriving (Eq, Show)

sectionLocation :: C.Document -> Text -> Span
sectionLocation document name = fromMaybe (C.origin document) (C.section name document)

optionLocation :: C.Document -> Text -> Text -> Span
optionLocation document name key = maybe (sectionLocation document name) location (C.option name key document)

missingField :: C.Document -> Text -> Text -> Validate a
missingField document name key = failure (sectionLocation document name) "missing-option" ("required option [" <> name <> "] " <> key)

decimalField :: C.Document -> Text -> Text -> (Double -> Bool) -> Maybe Double -> Validate Double
decimalField document name key predicate fallback = case C.option name key document of
    Nothing -> maybe (missingField document name key) pure fallback
    Just (Located loc text) -> case Number.decimal text of
        Just value | not (isNaN value || isInfinite value) && predicate value -> pure value
        _ -> failure loc "invalid-number" ("invalid value for [" <> name <> "] " <> key)

optionalDecimal :: C.Document -> Text -> Text -> (Double -> Bool) -> Validate (Maybe Double)
optionalDecimal document name key predicate = case C.option name key document of
    Nothing -> pure Nothing
    Just _ -> Just <$> decimalField document name key predicate Nothing

-- Only the motion-limit slice is consumed. Other raw sections/options remain
-- in Document for their own elaborators. This establishes neither configured
-- pins nor homing/thermal knowledge, and does not select an extrusion policy.
motion :: C.Document -> Report Motion
motion document = case runValidation raw of
    Report warnings (Left problems) -> Report warnings (Left problems)
    Report _ (Right ((kinematics,v,a,zv,za,ranges),(corner,cruise))) -> case runValidation
        ((,,,) <$> traverse checkRange ranges <*> vertical "max_z_velocity" v zv
            <*> vertical "max_z_accel" a za <*> deviation corner a) of
            Report warnings (Left problems) -> Report warnings (Left problems)
            Report _ (Right (bounds,zSpeed,zAcceleration,jd)) -> case M.machine kinematics bounds
                (millimetresPerSecond zSpeed) (millimetresPerSecondSquared zAcceleration) of
                    Right model -> Report [] (Right (Motion model (millimetresPerSecond v) (millimetresPerSecondSquared a) jd cruise))
                    Left problems -> Report [] (Left (fmap (\p -> Diagnostic Error (at "printer") "invalid-machine" (T.pack (show p))) problems))
  where
    at = sectionLocation document
    fieldAt = optionLocation document
    missing :: Text -> Text -> Validate a
    missing = missingField document
    number = decimalField document
    optional s k = optionalDecimal document s k (> 0)
    transform = case C.option "printer" "kinematics" document of
        Nothing -> missing "printer" "kinematics"
        Just (Located loc value) -> case value of
            "cartesian" -> pure M.Cartesian
            "corexy" -> pure M.CoreXY
            _ -> failure loc "unsupported-kinematics" "motion elaboration currently supports cartesian and corexy"
    range s = (s,,) <$> number s "position_min" (const True) (Just 0)
                    <*> number s "position_max" (const True) Nothing
    raw = (,) <$> limits <*> ((,)
        <$> number "printer" "square_corner_velocity" (>= 0) (Just 5)
        <*> number "printer" "minimum_cruise_ratio" (\r -> r >= 0 && r < 1) (Just 0.5))
    limits = (,,,,,) <$> transform <*> number "printer" "max_velocity" (> 0) Nothing
        <*> number "printer" "max_accel" (> 0) Nothing
        <*> optional "printer" "max_z_velocity" <*> optional "printer" "max_z_accel"
        <*> (Vector3 <$> range "stepper_x" <*> range "stepper_y" <*> range "stepper_z")
    -- The right-angle junction rule gives jd = v_corner^2 (sqrt 2 - 1) / a.
    -- Express it through a stopping distance so the speed/acceleration/length
    -- relationship remains dimensionally checked; this is nominal geometry.
    deviation corner acceleration =
        let jd = scale (2 * (sqrt 2 - 1)) (stoppingDistance (squareSpeed (millimetresPerSecond corner))
                (millimetresPerSecondSquared acceleration))
            value = inMillimetres jd
        in if isNaN value || isInfinite value
            then failure (fieldAt "printer" "square_corner_velocity") "invalid-junction-deviation"
                "square_corner_velocity and max_accel produce an unrepresentable junction deviation"
            else pure jd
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

-- The selected machine's global limits supply Klipper's extrusion-only defaults.
-- Geometry and admission policy do not establish a temperature or permission.
extrusion :: Motion -> Text -> C.Document -> Report E.Policy
extrusion global name document = case runValidation fields of
    Report notices (Left problems) -> Report notices (Left problems)
    Report notices (Right (filament,spec))
        | filament < E.nozzleDiameter spec -> Report notices (Left
            (Diagnostic Error (at "filament_diameter") "filament-diameter"
                "filament_diameter must be at least nozzle_diameter" :| []))
        | otherwise -> Report notices $ case E.policy spec of
            Right result -> Right result
            Left problems -> Left (fmap policyProblem problems)
  where
    at = optionLocation document name
    number = decimalField document name
    optional :: Text -> (Double -> a) -> Validate (Maybe a)
    optional key constructor = fmap constructor <$> optionalDecimal document name key (> 0)
    fields = build
        <$> (millimetres <$> number "nozzle_diameter" (> 0) Nothing)
        <*> (millimetres <$> number "filament_diameter" (> 0) Nothing)
        <*> optional "max_extrude_cross_section" squareMillimetres
        <*> optional "max_extrude_only_velocity" millimetresPerSecond
        <*> optional "max_extrude_only_accel" millimetresPerSecondSquared
        <*> (millimetres <$> number "max_extrude_only_distance" (>= 0) (Just 50))
        <*> (millimetresPerSecond <$> number "instantaneous_corner_velocity" (>= 0) (Just 1))
    build nozzle filament crossSection velocity acceleration distance corner =
        let area = scale pi (squareLength (scale 0.5 filament))
            defaultCrossSection = scale 4 (squareLength nozzle)
            defaultRatio = ratio defaultCrossSection area
        in (filament,E.Spec nozzle area (fromMaybe defaultCrossSection crossSection)
            (fromMaybe (scale defaultRatio (maximumSpeed global)) velocity)
            (fromMaybe (scale defaultRatio (maximumAcceleration global)) acceleration)
            distance corner)
    policyProblem problem = Diagnostic Error (at (case problem of
        E.InvalidNozzleDiameter -> "nozzle_diameter"
        E.InvalidFilamentArea -> "filament_diameter"
        E.InvalidCrossSection -> "max_extrude_cross_section"
        E.InvalidFilamentSpeed -> "max_extrude_only_velocity"
        E.InvalidFilamentAcceleration -> "max_extrude_only_accel"
        E.InvalidFilamentDistance -> "max_extrude_only_distance"
        E.InvalidInstantaneousSpeed -> "instantaneous_corner_velocity"
        _ -> "max_extrude_cross_section")) "invalid-extrusion-policy" (T.pack (show problem))

-- Retain the configured window even when advance is zero. Enabling smoothing
-- is a derived startup decision, not an editable independent switch.
data Pressure = Pressure !(Quantity Time Rational) !PA.Window deriving (Eq, Show)

pressureAdvance :: Pressure -> Quantity Time Rational
pressureAdvance (Pressure coefficient _) = coefficient

pressureWindow :: Pressure -> PA.Window
pressureWindow (Pressure _ window) = window

pressureMode :: Pressure -> PA.Mode
pressureMode (Pressure coefficient window)
    | coefficient == seconds 0 = PA.Disabled
    | otherwise = PA.Smoothed window

-- Startup rules: the coefficient is nonnegative; the full window is in (0,.2].
-- Runtime SET_PRESSURE_ADVANCE has a different zero-width rule and needs its
-- own transition semantics. Decimal rationals describe nominal configured times.
pressure :: Text -> C.Document -> Report Pressure
pressure name document = case runValidation fields of
    Report notices (Left problems) -> Report notices (Left problems)
    Report notices (Right (coefficient,width)) -> Report notices $ case PA.window width of
        Right window -> Right (Pressure coefficient window)
        Left problem -> Left (Diagnostic Error (optionLocation document name "pressure_advance_smooth_time")
            "invalid-pressure-window" (T.pack (show problem)) :| [])
  where
    fields = (,) <$> (seconds <$> nominal "pressure_advance" (>= 0) 0)
        <*> (seconds <$> nominal "pressure_advance_smooth_time" (\width -> width > 0 && width <= 1/5) (1/25))
    nominal key predicate fallback = case C.option name key document of
        Nothing -> pure fallback
        Just (Located loc text) -> case Number.rational text of
            Just value | predicate value -> pure value
            _ -> failure loc "invalid-number" ("invalid value for [" <> name <> "] " <> key)
