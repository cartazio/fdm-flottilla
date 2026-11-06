{-# LANGUAGE OverloadedStrings #-}
-- Klipper motion configuration chrome around the typed machine model.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration (Motion, motion, machine, maximumSpeed, maximumAcceleration) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)
import Fleetholm.Config.Klipper qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Mechanics
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Vector (Vector3 (..))

data Motion = Motion
    { machine :: !M.Machine
    , maximumSpeed :: !(Quantity Speed Double)
    , maximumAcceleration :: !(Quantity Acceleration Double) } deriving (Eq, Show)

-- Normalize finite decimal syntax before asking Read to perform conversion.
-- Python configuration floats allow leading/trailing decimal points, a leading
-- plus, exponents and digit separators; Haskell's Read grammar differs.
decimal :: Text -> Maybe Double
decimal input = do
    let original = T.unpack input
        digit c = c >= '0' && c <= '9'
        digits xs = not (null xs) && all digit xs
        sign ('+':xs) = ("",xs)
        sign ('-':xs) = ("-",xs)
        sign xs = ("",xs)
    if all (\(before,c,after) -> c /= '_' || digit before && digit after)
        (zip3 (' ':original) original (drop 1 original ++ " ")) then pure () else Nothing
    let (prefix,unsigned) = sign (filter (/= '_') original)
        (mantissa,exponentPart) = break (\c -> c == 'e' || c == 'E') unsigned
    suffix <- case exponentPart of
        [] -> Just ""
        _:rest -> let (s,ds) = sign rest in if digits ds then Just ("e" ++ s ++ ds) else Nothing
    normalized <- case break (== '.') mantissa of
        (whole,[]) | digits whole -> Just whole
        (whole,'.':fraction) | all digit whole && all digit fraction && not (null (whole ++ fraction)) ->
            Just ((if null whole then "0" else whole) ++ "." ++ (if null fraction then "0" else fraction))
        _ -> Nothing
    readMaybe (prefix ++ normalized ++ suffix)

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
        Just (Located loc text) -> case decimal text of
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
