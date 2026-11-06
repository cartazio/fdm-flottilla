-- Python-style, nonrecursive include patterns, applied one path component at a time.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.Glob (expand) where

import Control.Monad (filterM)
import Data.Char (toLower)
import Data.List (sort)
import System.Directory (doesDirectoryExist, doesPathExist, listDirectory)
import System.FilePath ((</>), dropTrailingPathSeparator, hasTrailingPathSeparator, splitDirectories, splitDrive)
import System.Info (os)

data Piece = Literal Char | Any | Star | Class Bool [Either Char (Char,Char)]

-- Python glob excludes hidden names unless the component starts with a literal
-- dot. ** has no recursive meaning without recursive=True, which Klipper omits.
expand :: FilePath -> IO [FilePath]
expand path = do
    candidates <- walk drive (map dropTrailingPathSeparator (splitDirectories rest))
    selected <- if hasTrailingPathSeparator path then filterM doesDirectoryExist candidates else pure candidates
    pure (sort selected)
  where
    (drive,rest) = splitDrive path
    walk directory [] = do
        exists <- doesPathExist directory
        pure [directory | exists]
    walk directory (component:remaining)
        | not (any (`elem` ("*?[" :: String)) component) = descend [directory </> component]
        | otherwise = do
            exists <- doesDirectoryExist directory
            names <- if exists then listDirectory directory else pure []
            let patternPieces = pieces (localCase component)
                visible name = take 1 component == "." || take 1 name /= "."
            descend [directory </> name | name <- names, visible name, matches patternPieces (localCase name)]
      where
        descend paths = do
            candidates <- if null remaining then pure paths else filterM doesDirectoryExist paths
            concat <$> traverse (\candidate -> walk candidate remaining) candidates

localCase :: String -> String
localCase = if os == "mingw32" then map toLower else id

pieces :: String -> [Piece]
pieces [] = []
pieces ('*':rest) = Star : pieces (dropWhile (== '*') rest)
pieces ('?':rest) = Any : pieces rest
pieces ('[':rest) = case bracket rest of
    Just (positive,body,remaining) -> Class positive (ranges body) : pieces remaining
    Nothing -> Literal '[' : pieces rest
pieces (c:rest) = Literal c : pieces rest

-- ! alone negates. A first ] is a member, not a closing bracket; malformed
-- classes leave [ literal. Splitting path components happens before this scan.
bracket :: String -> Maybe (Bool,String,String)
bracket input =
    let (positive,body) = case input of '!':rest -> (False,rest); _ -> (True,input)
        (prefix,tail') = case body of ']':rest -> ("]",rest); _ -> ("",body)
    in case break (== ']') tail' of
        (members,']':rest) -> Just (positive,prefix ++ members,rest)
        _ -> Nothing

ranges :: String -> [Either Char (Char,Char)]
ranges (a:'-':b:rest) = [Right (a,b) | a <= b] ++ ranges rest
ranges (c:rest) = Left c : ranges rest
ranges [] = []

-- Suffix dynamic programming: row[j] means this pattern suffix matches the
-- filename suffix at j. Star's row is the suffix disjunction of the next row.
-- This avoids the exponential backtracking of trying every star allocation.
matches :: [Piece] -> String -> Bool
matches patternPieces name = case foldr row (replicate (length name) False ++ [True]) patternPieces of
    result:_ -> result
    [] -> False
  where
    row Star next = suffixOr next
    row piece next = zipWith (\c accepted -> accepts piece c && accepted) name (drop 1 next) ++ [False]
    suffixOr [] = []
    suffixOr (value:rest) = let following = suffixOr rest
                          in (value || case following of x:_ -> x; [] -> False) : following
    accepts Any _ = True
    accepts (Literal expected) c = expected == c
    accepts (Class positive members) c = positive == any (either (== c) (\(lo,hi) -> lo <= c && c <= hi)) members
    accepts Star _ = True
