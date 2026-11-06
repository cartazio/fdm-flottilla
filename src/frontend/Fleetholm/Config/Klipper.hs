{-# LANGUAGE OverloadedStrings #-}
-- Single-source raw configuration candidate; includes/overlays remain explicit.
-- Author: Carter Schonwald
module Fleetholm.Config.Klipper (Document, parse, origin, section, option) where

import Data.Char (isSpace)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Diagnostic

type Sections = M.Map Text (Span,M.Map Text (Located Text))
data Document = Document !Span !Sections deriving (Eq, Show)
data Pending = Pending Text Text Int Span [Text]
data Build = Build Sections (Maybe Text) (Maybe Pending) [Diagnostic]

origin :: Document -> Span
origin (Document start _) = start
section :: Text -> Document -> Maybe Span
section name (Document _ sections) = fst <$> M.lookup name sections
option :: Text -> Text -> Document -> Maybe (Located Text)
option name key (Document _ sections) = M.lookup name sections >>= M.lookup (T.toLower key) . snd

-- Klipper strips every # suffix before RawConfigParser sees the text. A ;
-- starts an inline comment only at the beginning or after whitespace.
uncomment :: Text -> Text
uncomment = T.pack . go True . T.unpack
  where
    go _ [] = []
    go before (c:rest)
        | c == '#' || c == ';' && before = []
        | otherwise = c : go (isSpace c) rest

flush :: Build -> Build
flush state@(Build _ _ Nothing _) = state
flush (Build sections current (Just (Pending name key _ at parts)) errors) =
    Build (M.adjust (\(start,fields) -> (start,M.insert key value fields)) name sections) current Nothing errors
  where value = Located at (T.stripEnd (T.intercalate "\n" (reverse parts)))

parse :: FilePath -> Text -> Report Document
parse name input = case flush (foldl' line (Build M.empty Nothing Nothing []) (zip [1..] (T.lines input))) of
    Build sections _ _ errors -> Report [] $ case NE.nonEmpty (reverse errors) of
        Nothing -> Right (Document (Span (Source name 1) 1 1) sections)
        Just problems -> Left problems
  where
    line state@(Build sections current pending errors) (number,raw)
        | "#*#" `T.isPrefixOf` T.stripStart raw = problem "unsupported-autosave" "autosave overlays require a separate configuration layer" state
        | T.null value = case pending of
            Just (Pending s k i loc parts) | T.null (T.strip raw) -> Build sections current (Just (Pending s k i loc ("":parts))) errors
            _ -> state
        | Just (Pending s k i loc parts) <- pending, indent > i =
            Build sections current (Just (Pending s k i loc (value:parts))) errors
        | "[" `T.isPrefixOf` value = header (flush state)
        | otherwise = field (flush state)
      where
        text = uncomment raw
        value = T.strip text
        indent = T.length (T.takeWhile isSpace raw)
        at = Span (Source name number) (indent+1) (T.length (T.stripEnd text)+1)
        problem code message (Build ss cc pp es) = Build ss cc pp (Diagnostic Error at code message:es)
        header cleared@(Build ss _ _ es) = case T.stripPrefix "[" value >>= T.stripSuffix "]" of
            Just label | "include " `T.isPrefixOf` label ->
                problem "unsupported-include" "include resolution is not implemented by the single-source parser" (Build ss Nothing Nothing es)
            Just "DEFAULT" -> problem "unsupported-defaults" "DEFAULT inheritance is not implemented" (Build ss Nothing Nothing es)
            Just label | not (T.null label) ->
                Build (M.insertWith (\_ previous -> previous) label (at,M.empty) ss) (Just label) Nothing es
            _ -> problem "invalid-section" "expected a nonempty [section] header" cleared
        field cleared@(Build ss cc _ es) = case (cc,T.break (\c -> c == ':' || c == '=') value) of
            (Nothing,_) -> problem "missing-section" "option appears before a section" cleared
            (Just s,(key,suffix)) | not (T.null suffix) && not (T.null (T.strip key)) ->
                Build ss cc (Just (Pending s (T.toLower (T.strip key)) indent at [T.strip (T.drop 1 suffix)])) es
            _ -> problem "invalid-option" "expected an option name followed by : or =" cleared
