-- A deliberately small syntax/semantics witness: one axis, modal addressing,
-- feed validation and limiting. NOT the full G-code AST or an approved API.
-- Author: Carter Schonwald
module Fleetholm.Reference.Command
    ( Mode (..), Modal (..), MoveSyntax (..), Motion (..), Policy (..), validate
    ) where

import Fleetholm.Reference.Diagnostic

data Mode = Absolute | Relative deriving (Eq, Show)
data Modal = Modal !Mode !Rational !Rational deriving (Eq, Show)

-- Numeric words after lexical parsing. Rational is the exact reference model.
data MoveSyntax = MoveSyntax !(Maybe Rational) !(Maybe Rational) deriving (Eq, Show)
data Motion = Motion !Rational !Rational !Rational deriving (Eq, Show)
-- This experiment assumes a separately validated policy: low <= high, max > 0.
data Policy = Policy !Rational !Rational !Rational deriving (Eq, Show)

validate :: Policy -> Modal -> MoveSyntax -> Validate (Motion, Modal)
validate (Policy low high maxFeed) (Modal mode position feed) (MoveSyntax x f) =
    assemble <$> checkPosition <*> checkFeed
  where
    target = case (mode, x) of
        (_, Nothing) -> position
        (Absolute, Just value) -> value
        (Relative, Just value) -> position + value
    requestedFeed = maybe feed id f
    checkPosition
        | target < low || target > high = failure (Diagnostic "X" "position out of bounds")
        | otherwise = pure target
    checkFeed
        | requestedFeed <= 0 = failure (Diagnostic "F" "feed must be positive")
        | requestedFeed > maxFeed =
            warning (Warning "F" "feed limited by configured maximum") *> pure maxFeed
        | otherwise = pure requestedFeed
    assemble targetPosition actualFeed =
        (Motion position targetPosition actualFeed, Modal mode targetPosition actualFeed)
