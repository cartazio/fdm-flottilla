{-# LANGUAGE OverloadedStrings #-}
-- Firmware identity data and schema resolution, not connection ownership.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Dictionary
    ( Dictionary, Problem (..), parse, identify, raw, commandId, responseId, stepperTags, clockRate ) where

import Codec.Compression.Zlib.Internal qualified as Zlib
import Data.Aeson ((.:), (.:?), (.!=))
import Data.Aeson qualified as JSON
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Int (Int32)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as Clock

-- Keep the original uncompressed dictionary, including metadata/enumerations
-- not interpreted by this slice. Parsing alone proves no live device identity.
data Dictionary = Dictionary !ByteString !(Map Text Int32) !(Map Text Int32) !(Map Text JSON.Value)
    deriving (Eq, Show)

data Problem = InvalidJSON !String | InvalidSchema !String
    | DuplicateMessageIds ![(Int32,[Text])]
    | MissingCommand !Text | MissingResponse !Text | InvalidStepperTags !Command.TagProblem
    | MissingClockFrequency | InvalidClockFrequency
    | InvalidCompression !String | TrailingCompressedData
    deriving (Eq, Show)

raw :: Dictionary -> ByteString
raw (Dictionary bytes _ _ _) = bytes

-- Decode a complete uncompressed dictionary. Full schemas, not just command
-- names, select the typed codec. Other schemas need not be understood yet.
parse :: ByteString -> Either Problem Dictionary
parse bytes = do
    value <- first InvalidJSON (JSON.eitherDecodeStrict' bytes)
    (commands,responses,outputs,constants) <- first InvalidSchema (parseEither tables value)
    let ids = Map.fromListWith (++) [(identifier,[kind <> ": " <> format]) |
            (kind,messages) <- [("command",commands),("response",responses),("output",outputs)],
            (format,identifier) <- Map.toList messages]
        collisions = Map.toAscList (Map.filter ((> 1) . length) ids)
    if null collisions then Right (Dictionary bytes commands responses constants)
        else Left (DuplicateMessageIds collisions)
  where
    tables :: JSON.Value -> Parser (Map Text Int32,Map Text Int32,Map Text Int32,Map Text JSON.Value)
    tables = JSON.withObject "Klipper dictionary" $ \object -> (,,,)
        <$> object .: "commands" <*> object .: "responses"
        <*> object .:? "output" .!= Map.empty <*> object .:? "config" .!= Map.empty

-- The incremental zlib interface reports malformed/truncated input as values.
-- Its fold requires successful stream termination before publishing any output;
-- a checksum error after emitted chunks therefore cannot yield a dictionary.
identify :: ByteString -> Either Problem Dictionary
identify bytes = do
    chunks <- Zlib.foldDecompressStreamWithInput
        (\chunk rest -> (chunk :) <$> rest)
        (\rest -> if L.null rest then Right [] else Left TrailingCompressedData)
        (Left . InvalidCompression . show)
        (Zlib.decompressST Zlib.zlibFormat Zlib.defaultDecompressParams)
        (L.fromStrict bytes)
    parse (B.concat chunks)

commandId, responseId :: Text -> Dictionary -> Either Problem Int32
commandId format (Dictionary _ commands _ _) = maybe (Left (MissingCommand format)) Right (Map.lookup format commands)
responseId format (Dictionary _ _ responses _) = maybe (Left (MissingResponse format)) Right (Map.lookup format responses)

stepperTags :: Dictionary -> Either Problem (Command.Tags device)
stepperTags dictionary = do
    queue <- require "queue_step oid=%c interval=%u count=%hu add=%hi"
    direction <- require "set_next_step_dir oid=%c dir=%c"
    reset <- require "reset_step_clock oid=%c clock=%u"
    first InvalidStepperTags (Command.tags queue direction reset)
  where
    require format = Command.tag <$> commandId format dictionary

-- Nominal firmware tick frequency is not a measured clock correspondence.
-- The connection's clock estimator still supplies anchors and drift bounds.
clockRate :: Dictionary -> Either Problem (Clock.Rate device)
clockRate (Dictionary _ _ _ constants) = case Map.lookup "CLOCK_FREQ" constants of
    Nothing -> Left MissingClockFrequency
    Just (JSON.Number frequency) -> first (const InvalidClockFrequency) (Clock.rate (toRational frequency))
    Just _ -> Left InvalidClockFrequency
