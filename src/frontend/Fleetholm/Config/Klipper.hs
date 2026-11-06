{-# LANGUAGE OverloadedStrings #-}
-- Configuration candidate; filesystem resolution remains at the boundary.
-- Author: Carter Schonwald
module Fleetholm.Config.Klipper
    ( Document, File (..), Configuration, effective, saved
    , parse, parseWithIncludes, parseMain, origin, section, option
    ) where

import Control.Monad (foldM)
import Data.Char (isSpace)
import Data.List (find, sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Diagnostic

type Sections = M.Map Text (Span,M.Map Text (Located Text))
data Document = Document !Span !Sections deriving (Eq, Show)
data Configuration = Configuration { effective :: !Document, saved :: !Document }
    deriving (Eq, Show)
-- Lookup names determine include context, diagnostics and override ordering.
-- Identity determines only recursion; resolving an alias must not reorder it
-- or change the directory used by its relative includes.
data File key = File { filename :: !FilePath, identity :: !key, contents :: !Text }
    deriving (Eq, Show)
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
parse name input = finish name (foldl' (line name) empty (zip [1..] (T.lines input)))

-- Only the main file carries an autosave layer. In included files #*# lines
-- remain comments. Ordinary values (including includes) dominate saved fields.
parseMain :: (Monad m, Eq key)
    => (FilePath -> Located Text -> m (Either Text [File key]))
    -> File key -> m (Report Configuration)
parseMain resolve root = do
    let (warnings,regularText,savedLines) = autosave (filename root) (contents root)
        asRegular file = file { contents = autosaveComments (contents file) }
        resolveRegular name patternText = fmap (fmap (map asRegular)) (resolve name patternText)
    Report notices regularResult <- parseWithIncludes resolveRegular (asRegular root { contents = regularText })
    pure $ case regularResult of
        Left problems -> Report (warnings ++ notices) (Left problems)
        Right regular ->
            let Report savedNotices savedResult = finish (filename root)
                    (foldl' (lineFrom (filename root) 4) empty (unshadowed regular savedLines))
            in Report (warnings ++ notices ++ savedNotices)
                (fmap (\savedDocument -> Configuration (defaults regular savedDocument) savedDocument) savedResult)

defaults :: Document -> Document -> Document
defaults (Document start regular) (Document _ fallback) = Document start (M.unionWith combine regular fallback)
  where combine (at,fields) (_,otherFields) = (at,M.union fields otherFields)

autosaveHeader :: Text
autosaveHeader = "\n#*# <---------------------- SAVE_CONFIG ---------------------->\n#*# DO NOT EDIT THIS BLOCK OR BELOW. The contents are auto-generated.\n#*#\n"

autosaveComments :: Text -> Text
autosaveComments = T.unlines . map hide . T.lines
  where hide text | "#*#" `T.isPrefixOf` T.stripStart text = "#"
                  | otherwise = text

-- Corrupt envelopes are ignored with a warning, as in the pinned reader.
-- Numbered lines survive extraction; removing #*# adds four source columns.
autosave :: FilePath -> Text -> ([Diagnostic],Text,[(Int,Text)])
autosave name input
    | T.null suffix = case find marker numbered of
        Nothing -> ([],input,[])
        Just bad -> corrupt bad "autosave markers appear without a complete SAVE_CONFIG header"
    | Just bad <- find marker (zip [1..] (T.lines regular)) =
        corrupt bad "autosave markers precede the SAVE_CONFIG header"
    | autosaveHeader `T.isInfixOf` payload =
        corrupt (headerLine,"#*# <SAVE_CONFIG>") "multiple SAVE_CONFIG headers"
    | Just bad <- find (not . valid . snd) savedLines =
        corrupt bad "unprefixed or malformed text follows the SAVE_CONFIG header"
    | otherwise = ([],regular,[(number,T.drop 4 text) | (number,text) <- savedLines])
  where
    numbered = zip [1..] (T.lines input)
    (regular,suffix) = T.breakOn autosaveHeader input
    payload = T.drop (T.length autosaveHeader) suffix
    headerLine = T.count "\n" regular + 2
    firstSavedLine = T.count "\n" regular + T.count "\n" autosaveHeader + 1
    savedLines = trim (zip [firstSavedLine..] (T.lines payload))
    trim = reverse . dropWhile blank . reverse . dropWhile blank
    blank = T.null . T.strip . snd
    marker = T.isPrefixOf "#*#" . T.stripStart . snd
    valid text = text == "#*#" || "#*# " `T.isPrefixOf` text
    corrupt (number,text) message =
        ([Diagnostic Warning (Span (Source name number) 1 (T.length text+1)) "autosave-corrupt" message],input,[])

-- Match the pinned duplicate suppressor before parsing the saved syntax. In
-- particular a shadowed malformed field and its continuation are comments,
-- not parse errors. Blank/comment lines do not change the duplicate state.
unshadowed :: Document -> [(Int,Text)] -> [(Int,Text)]
unshadowed regular = go Nothing False
  where
    go _ _ [] = []
    go current duplicate (entry@(_,raw):rest)
        | T.null text = entry : go current duplicate rest
        | isSpace (T.head text) = if duplicate then go current duplicate rest else entry : go current duplicate rest
        | "[" `T.isPrefixOf` text = entry : go (Just (T.strip (T.dropEnd 1 (T.drop 1 text)))) False rest
        | Just name <- current, Just _ <- option name (T.takeWhile fieldChar text) regular = go current True rest
        | otherwise = entry : go current False rest
      where text = T.stripEnd (T.takeWhile (\c -> c /= '#' && c /= ';') raw)
    fieldChar c = c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z' || c >= '0' && c <= '9' || c == '_'

-- The resolver receives the containing filename and located include pattern.
-- Return lookup names, stable identities and contents, including for the root.
-- Identity equality detects active recursion, not prior visits.
-- Matching and reading belong to the resolver; ordering and overrides belong here.
-- A resolver failure is a diagnostic, not a partially accepted expansion.
parseWithIncludes :: (Monad m, Eq key)
    => (FilePath -> Located Text -> m (Either Text [File key]))
    -> File key -> m (Report Document)
parseWithIncludes resolve root = finish (filename root) <$> walk [] root empty
  where
    walk parents file initial = boundary <$> foldM step (boundary initial) (zip [1..] (T.lines (contents file)))
      where
        name = filename file
        ancestry = identity file:parents
        step state numbered@(number,raw) = case include raw of
            Nothing -> pure (line name state numbered)
            Just (patternText,width) -> do
                let at = Span (Source name number) 1 (width+1)
                    cleared = boundary state
                    problem code message = addError at code message cleared
                result <- resolve name (Located at patternText)
                case result of
                    Left message -> pure (problem "include-resolution" message)
                    Right [] | not (T.any (`elem` ("*?[" :: String)) patternText) ->
                        pure (problem "missing-include" ("include file does not exist: " <> patternText))
                    Right files -> foldM (child at) cleared (sortOn filename files)
        child at state included
            | identity included `elem` ancestry = pure (addError at "recursive-include" ("recursive include of " <> T.pack (filename included)) state)
            | otherwise = walk ancestry included state

-- Match the pinned loader's anchored, greedy section recognizer before INI
-- whitespace/semicolon handling. The last ] closes the header; suffixes are
-- ignored. Indented headers are not include directives in that loader.
include :: Text -> Maybe (Text,Int)
include raw = do
    opened <- T.stripPrefix "[" (T.takeWhile (/= '#') raw)
    let (closed,_) = T.breakOnEnd "]" opened
    if T.null closed then Nothing else do
        patternText <- T.stripPrefix "include " (T.dropEnd 1 closed)
        pure (T.strip patternText,T.length closed+1)

empty :: Build
empty = Build M.empty Nothing Nothing []

-- Each include ends a RawConfigParser read_file chunk. Accumulated values
-- survive; current section and continuation state do not cross that boundary.
boundary :: Build -> Build
boundary state = case flush state of
    Build sections _ _ errors -> Build sections Nothing Nothing errors

addError :: Span -> Text -> Text -> Build -> Build
addError at code message (Build ss cc pp es) = Build ss cc pp (Diagnostic Error at code message:es)

finish :: FilePath -> Build -> Report Document
finish name state = case flush state of
    Build sections _ _ errors -> Report [] $ case NE.nonEmpty (reverse errors) of
        Nothing -> Right (Document (Span (Source name 1) 1 1) sections)
        Just problems -> Left problems

line :: FilePath -> Build -> (Int,Text) -> Build
line name = lineFrom name 0

lineFrom :: FilePath -> Int -> Build -> (Int,Text) -> Build
lineFrom name columnOffset state@(Build sections current pending errors) (number,raw)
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
    at = Span (Source name number) (columnOffset+indent+1) (columnOffset+T.length (T.stripEnd text)+1)
    problem = addError at
    header cleared@(Build ss _ _ es) = case T.stripPrefix "[" value >>= T.stripSuffix "]" of
        Just label | "include " `T.isPrefixOf` label ->
            problem "unsupported-include" "include header requires a resolver and must begin at column one" (Build ss Nothing Nothing es)
        Just "DEFAULT" -> problem "unsupported-defaults" "DEFAULT inheritance is not implemented" (Build ss Nothing Nothing es)
        Just label | not (T.null label) ->
            Build (M.insertWith (\_ previous -> previous) label (at,M.empty) ss) (Just label) Nothing es
        _ -> problem "invalid-section" "expected a nonempty [section] header" cleared
    field cleared@(Build ss cc _ es) = case (cc,T.break (\c -> c == ':' || c == '=') value) of
        (Nothing,_) -> problem "missing-section" "option appears before a section" cleared
        (Just s,(key,suffix)) | not (T.null suffix) && not (T.null (T.strip key)) ->
            Build ss cc (Just (Pending s (T.toLower (T.strip key)) indent at [T.strip (T.drop 1 suffix)])) es
        _ -> problem "invalid-option" "expected an option name followed by : or =" cleared
