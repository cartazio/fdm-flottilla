{-# LANGUAGE OverloadedStrings #-}
-- Klipper-dialect command syntax, pinned-source research slice.
-- Author: Carter Schonwald
module Fleetholm.GCode.Syntax
    ( Parameter (..), Command (..), Block (..), parseBlock, parseBlockV, parseLine
    ) where

import Data.Char (isAsciiLower, isAsciiUpper, isSpace, toUpper)
import Data.List (mapAccumL)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Diagnostic

data Parameter = Parameter
    { parameterName :: !Text, parameterValue :: !Text, parameterSpan :: !Span }
    deriving (Eq, Show)
data Command = Command
    { commandName :: !Text, commandSpan :: !Span, parameters :: ![Parameter]
    , originalLine :: !Text, lineNumber :: !(Maybe Text), checksum :: !(Maybe Text)
    } deriving (Eq, Show)
newtype Block = Block [Command] deriving (Eq, Show)

parseBlock :: FilePath -> Text -> Report Block
parseBlock name = runValidation . parseBlockV name

parseBlockV :: FilePath -> Text -> Validate Block
parseBlockV name input = Block . concat <$>
    traverse (uncurry parseLine) (zip (map (Source name) [1..]) (T.lines input))

parseLine :: Source -> Text -> Validate [Command]
parseLine origin' input
    | T.null (T.strip body) = pure []
    | otherwise = case lexWords origin' 1 (T.unpack body) of
        Left span' -> failure span' "syntax" "expected a command or parameter word"
        Right words' ->
            let (number, remaining) = case words' of
                    p : rest | parameterName p == "N" -> (Just (parameterValue p), rest)
                    _ -> (Nothing, words')
            in case remaining of
                [] -> failure whole "missing-command" "line number has no command"
                c : ps ->
                    let commandLocation = parameterSpan c
                        name = T.toUpper . T.strip $
                            T.take (endColumn commandLocation - startColumn commandLocation)
                            (T.drop (startColumn commandLocation - 1) input)
                        fields = filter ((/= "*") . parameterName) ps
                        checksums = [parameterValue p | p <- ps, parameterName p == "*"]
                        cs = case reverse checksums of [] -> Nothing; x : _ -> Just x
                        result fs checksum' = [Command name (parameterSpan c) fs input number checksum']
                    in if traditional name
                        then duplicateWarnings fields *> pure (result fields cs)
                        else let offset = endColumn commandLocation - 1
                                 suffix = T.drop offset input
                                 (raw, extendedChecksum) = case number of
                                     Nothing -> (suffix, Nothing)
                                     Just _ -> stripChecksum suffix
                             in (\fs -> result fs extendedChecksum) <$>
                                extendedParameters origin' (offset + 1) raw
  where
    body = T.takeWhile (/= ';') input
    whole = Span origin' 1 (T.length body + 1)

traditional :: Text -> Bool
traditional name = case T.unpack name of
    a : b : _ -> isAsciiUpper a && b >= '0' && b <= '9'
    _ -> False

-- Upstream strips a trailing numeric checksum from raw extended parameters
-- when a line-number prefix was present, not from ordinary unnumbered input.
stripChecksum :: Text -> (Text, Maybe Text)
stripChecksum input =
    let trimmed = T.stripEnd input
        (prefix, suffix) = T.breakOnEnd "*" trimmed
    in if not (T.null prefix) && not (T.null suffix) && T.all (\c -> c >= '0' && c <= '9') suffix
        then (T.dropEnd 1 prefix, Just suffix)
        else (input, Nothing)

extendedParameters :: Source -> Int -> Text -> Validate [Parameter]
extendedParameters origin' column input = case shellWords origin' column (T.unpack input) of
    Left (span', message) -> failure span' "extended-syntax" message
    Right words' ->
        let parsed = traverse parameter words'
        in case runValidation parsed of
            Report _ (Right fields) -> duplicateWarnings fields *> pure fields
            _ -> parsed
  where
    parameter (Located span' word) =
        let (key, suffix) = T.breakOn "=" word
        in if T.null suffix
            then failure span' "extended-parameter" "expected KEY=value"
            else pure (Parameter (T.toUpper key) (T.drop 1 suffix) span')

data Quoting = Unquoted | SingleQuoted | DoubleQuoted deriving (Eq)

-- The selected dialect uses POSIX shlex with whitespace_split and #; comments.
-- Quotes concatenate word fragments; only double-quote and backslash are
-- unescaped inside double quotes. This is lexical handling, not shell execution.
shellWords :: Source -> Int -> String -> Either (Span, Text) [Located Text]
shellWords origin' = scan
  where
    scan column input = case input of
        [] -> Right []
        c : rest | isSpace c -> scan (column + 1) rest
                 | c == '#' || c == ';' -> Right []
        _ -> word column column Unquoted [] input
    word start column quote acc input = case (quote, input) of
        (Unquoted, []) -> Right [finish start column acc]
        (_, []) -> Left (Span origin' start column, "unterminated quoted parameter")
        (Unquoted, c : rest)
            | isSpace c -> (finish start column acc :) <$> scan (column + 1) rest
            | c == '#' || c == ';' -> Right [finish start column acc]
            | c == '\'' -> word start (column + 1) SingleQuoted acc rest
            | c == '"' -> word start (column + 1) DoubleQuoted acc rest
            | c == '\\' -> case rest of
                [] -> Left (Span origin' column (column + 1), "trailing escape in parameter")
                next : more -> word start (column + 2) Unquoted (next : acc) more
            | otherwise -> word start (column + 1) Unquoted (c : acc) rest
        (SingleQuoted, c : rest)
            | c == '\'' -> word start (column + 1) Unquoted acc rest
            | otherwise -> word start (column + 1) SingleQuoted (c : acc) rest
        (DoubleQuoted, c : rest)
            | c == '"' -> word start (column + 1) Unquoted acc rest
            | c == '\\' -> case rest of
                [] -> Left (Span origin' column (column + 1), "trailing escape in parameter")
                next : more | next == '"' || next == '\\' -> word start (column + 2) DoubleQuoted (next : acc) more
                            | otherwise -> word start (column + 2) DoubleQuoted (next : '\\' : acc) more
            | otherwise -> word start (column + 1) DoubleQuoted (c : acc) rest
    finish start end acc = Located (Span origin' start end) (T.pack (reverse acc))

lexWords :: Source -> Int -> String -> Either Span [Parameter]
lexWords origin' column remaining =
    let (spaces, input) = span isSpace remaining
        start = column + length spaces
    in case input of
        [] -> Right []
        c : _ | not (keyChar c || c == '*') -> Left (Span origin' start (start + 1))
        _ ->
            let (key, afterKey) = case input of
                    '*' : afterStar -> ("*", afterStar)
                    _ -> span keyChar input
                (raw, rest) = break (\c -> keyChar c || c == '*') afterKey
                next = start + length key + length raw
                end = next - length (takeWhile isSpace (reverse raw))
                word = Parameter (T.pack (map toUpper key)) (T.strip (T.pack raw))
                    (Span origin' start end)
            in (word :) <$> lexWords origin' next rest
  where
    keyChar c = isAsciiUpper c || isAsciiLower c || c == '_'

duplicateWarnings :: [Parameter] -> Validate ()
duplicateWarnings fields = sequenceA_ checks
  where
    (_, checks) = mapAccumL visit Set.empty fields
    visit seen p =
        let key = parameterName p
            check = if Set.member key seen
                then warning (parameterSpan p) "duplicate-word" (key <> " repeated; last value wins")
                else pure ()
        in (Set.insert key seen, check)

sequenceA_ :: Applicative f => [f a] -> f ()
sequenceA_ = foldr (*>) (pure ())
