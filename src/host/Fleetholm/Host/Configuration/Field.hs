{-# LANGUAGE OverloadedStrings #-}
-- Shared located field readers at the configuration boundary.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.Field
    ( sectionLocation, optionLocation, missingField, decimalField, optionalDecimal ) where

import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Fleetholm.Config.Klipper qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Number qualified as Number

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
