{-# LANGUAGE OverloadedStrings #-}
-- Klipper-dialect traditional command syntax, pinned-source research slice.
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
                        result = Command name (parameterSpan c) fields input number cs
                    in duplicateWarnings fields *> pure [result]
  where
    body = T.takeWhile (/= ';') input
    whole = Span origin' 1 (T.length body + 1)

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
