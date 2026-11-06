{-# LANGUAGE OverloadedStrings #-}
-- Firmware identity data and schema resolution, not connection ownership.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Dictionary
    ( Dictionary, Problem (..), parse, identify, raw, commandId, responseId, enumerationValue, reservations, wordConstant, stepperTags, clockRate ) where

import Codec.Compression.Zlib.Internal qualified as Zlib
import Data.Aeson ((.:), (.:?), (.!=))
import Data.Aeson qualified as JSON
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Int (Int32)
import Data.Char (ord)
import Data.List (nub)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Clock qualified as Clock

-- Keep the original uncompressed dictionary, including uninterpreted metadata.
-- Parsing alone proves no live device identity.
data Dictionary = Dictionary !ByteString !(Map Text Int32) !(Map Text Int32) !(Map Text JSON.Value) !(Map Text JSON.Value)
    deriving (Eq, Show)

data Problem = InvalidJSON !String | InvalidSchema !String
    | DuplicateMessageIds ![(Int32,[Text])]
    | MissingCommand !Text | MissingResponse !Text | InvalidStepperTags !Command.TagProblem
    | MissingClockFrequency | InvalidClockFrequency
    | MissingEnumeration !Text | InvalidEnumeration !Text !String | UnknownEnumerationValue !Text !Text
    | AmbiguousEnumerationValue !Text !Text ![Word32]
    | InvalidReservation !Text
    | InvalidWordConstant !Text
    | InvalidCompression !String | TrailingCompressedData
    deriving (Eq, Show)

raw :: Dictionary -> ByteString
raw (Dictionary bytes _ _ _ _) = bytes

-- Decode a complete uncompressed dictionary. Full schemas, not just command
-- names, select the typed codec. Other schemas need not be understood yet.
parse :: ByteString -> Either Problem Dictionary
parse bytes = do
    value <- first InvalidJSON (JSON.eitherDecodeStrict' bytes)
    (commands,responses,outputs,constants,enums) <- first InvalidSchema (parseEither tables value)
    let ids = Map.fromListWith (++) [(identifier,[kind <> ": " <> format]) |
            (kind,messages) <- [("command",commands),("response",responses),("output",outputs)],
            (format,identifier) <- Map.toList messages]
        collisions = Map.toAscList (Map.filter ((> 1) . length) ids)
    if null collisions then Right (Dictionary bytes commands responses constants enums)
        else Left (DuplicateMessageIds collisions)
  where
    tables :: JSON.Value -> Parser (Map Text Int32,Map Text Int32,Map Text Int32,Map Text JSON.Value,Map Text JSON.Value)
    tables = JSON.withObject "Klipper dictionary" $ \object -> (,,,,)
        <$> object .: "commands" <*> object .: "responses"
        <*> object .:? "output" .!= Map.empty <*> object .:? "config" .!= Map.empty
        <*> object .:? "enumerations" .!= Map.empty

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
commandId format (Dictionary _ commands _ _ _) = maybe (Left (MissingCommand format)) Right (Map.lookup format commands)
responseId format (Dictionary _ _ responses _ _) = maybe (Left (MissingResponse format)) Right (Map.lookup format responses)

-- Resolve range entries arithmetically, without expanding them. The pinned
-- producer uses ASCII decimal suffixes; expansion canonicalizes leading zeros.
-- Conflicting overlapping definitions are rejected instead of choosing by JSON
-- member order. Different names may still resolve to the same wire value.
enumerationValue :: Text -> Text -> Dictionary -> Either Problem Word32
enumerationValue kind key (Dictionary _ _ _ _ enums) = do
    value <- maybe (Left (MissingEnumeration kind)) Right (Map.lookup kind enums)
    table <- first (InvalidEnumeration kind) (parseEither JSON.parseJSON value :: Either String (Map Text JSON.Value))
    matches <- traverse match (Map.toList table)
    case nub [number | Just number <- matches] of
        [] -> Left (UnknownEnumerationValue kind key)
        [number] -> Right number
        numbers -> Left (AmbiguousEnumerationValue kind key numbers)
  where
    invalid message = Left (InvalidEnumeration kind message)
    integer value = first (InvalidEnumeration kind) (parseEither JSON.parseJSON value :: Either String Integer)
    validWord n = n >= 0 && n <= toInteger (maxBound :: Word32)
    match (name,value@(JSON.Number _)) = do
        number <- integer value
        if not (validWord number) then invalid "enumeration value is outside uint32"
            else Right (if name == key then Just (fromInteger number) else Nothing)
    match (name,value) = do
        pair <- first (InvalidEnumeration kind) (parseEither JSON.parseJSON value :: Either String [Integer])
        case pair of
            [base,count] | validWord base && count >= 0 && (count == 0 || validWord (base+count-1)) ->
                let (digits,root) = Text.span asciiDigit (Text.reverse name)
                    firstIndex = decimal (Text.reverse digits)
                in Right $ do
                    suffix <- Text.stripPrefix (Text.reverse root) key
                    if Text.null suffix || not (Text.all asciiDigit suffix) then Nothing else do
                        let index = decimal suffix
                            offset = index-firstIndex
                        if Text.pack (show index) /= suffix || offset < 0 || offset >= count then Nothing
                            else Just (fromInteger (base+offset))
            _ -> invalid "enumeration range must contain a uint32 base and nonnegative bounded count"
    asciiDigit c = c >= '0' && c <= '9'
    decimal = Text.foldl' (\n c -> n*10 + toInteger (ord c-ord '0')) 0

stepperTags :: Dictionary -> Either Problem (Command.Tags device)
stepperTags dictionary = do
    queue <- require "queue_step oid=%c interval=%u count=%hu add=%hi"
    direction <- require "set_next_step_dir oid=%c dir=%c"
    reset <- require "reset_step_clock oid=%c clock=%u"
    first InvalidStepperTags (Command.tags queue direction reset)
  where
    require format = Command.tag <$> commandId format dictionary

-- Firmware-reserved pin names and the service claiming them. Names remain
-- symbolic here; the object compiler compares resolved physical identities.
reservations :: Dictionary -> Either Problem [(Text,Text)]
reservations (Dictionary _ _ _ constants _) = concat <$> traverse entry
    [(name,value) | (name,value) <- Map.toList constants, "RESERVE_PINS_" `Text.isPrefixOf` name]
  where
    entry (name,JSON.String value) = Right
        [(Text.drop (Text.length "RESERVE_PINS_") name,Text.strip pin) | pin <- Text.splitOn "," value, not (Text.null (Text.strip pin))]
    entry (name,_) = Left (InvalidReservation name)

-- Nominal firmware tick frequency is not a measured clock correspondence.
-- The connection's clock estimator still supplies anchors and drift bounds.
clockRate :: Dictionary -> Either Problem (Clock.Rate device)
clockRate (Dictionary _ _ _ constants _) = case Map.lookup "CLOCK_FREQ" constants of
    Nothing -> Left MissingClockFrequency
    Just (JSON.Number frequency) -> first (const InvalidClockFrequency) (Clock.rate (toRational frequency))
    Just _ -> Left InvalidClockFrequency

-- Absence and malformed capability metadata are distinct. The firmware's
-- numeric constants are JSON numbers, not strings or truthy JSON values.
wordConstant :: Text -> Dictionary -> Either Problem (Maybe Word32)
wordConstant name (Dictionary _ _ _ constants _) = case Map.lookup name constants of
    Nothing -> Right Nothing
    Just value -> case parseEither JSON.parseJSON value :: Either String Word32 of
        Left _ -> Left (InvalidWordConstant name)
        Right number -> Right (Just number)
