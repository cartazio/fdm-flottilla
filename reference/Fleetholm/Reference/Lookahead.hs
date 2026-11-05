-- Experimental boundary-transformer algebra, not an approved planner API.
-- Author: Carter Schonwald
-- Source anchor: Klipper toolhead.py LookAheadQueue.flush, revision
-- 0cee841e31d701595b3e509a0b502f6e320f52a8. Only the braking-bound recurrence
-- is modelled. Minimum-cruise-ratio, junction geometry and prefix commitment
-- are NOT modelled by this experiment.
module Fleetholm.Reference.Lookahead
    ( Limit, mkLimit, apply, scanBounds, summaryBounds
    , NumericError (..), packedBounds
    ) where

import Control.Monad.ST (ST, runST)
import Data.Array.ST (STUArray, getElems, newArray, readArray, writeArray)

-- Nothing denotes an unbounded cap, not a floating-point infinity.
-- Rational is a reference denotation, not the proposed runtime number type.
data Limit = Limit !(Maybe Rational) !Rational
    deriving (Eq, Show)

mkLimit :: Rational -> Rational -> Maybe Limit
mkLimit cap budget
    | cap < 0 || budget < 0 = Nothing
    | otherwise = Just (Limit (Just cap) budget)

capMin :: Maybe Rational -> Maybe Rational -> Maybe Rational
capMin Nothing b = b
capMin a Nothing = a
capMin (Just a) (Just b) = Just (min a b)

instance Semigroup Limit where
    Limit c b <> Limit d e = Limit (capMin c ((+ b) <$> d)) (b + e)

instance Monoid Limit where
    mempty = Limit Nothing 0

-- Algebraically defined on Rational; physical callers use nonnegative exit
-- bounds. A dimensioned, validated public API remains a design decision.
apply :: Limit -> Rational -> Rational
apply (Limit cap budget) exit = maybe reachable (`min` reachable) cap
  where
    reachable = exit + budget

scanBounds :: [Limit] -> Rational -> [Rational]
scanBounds xs exit = scanr apply exit xs

summaryBounds :: [Limit] -> Rational -> [Rational]
summaryBounds xs exit = map (`apply` exit) (scanr (<>) mempty xs)

data NumericError = NonFinite | Negative | Overflow
    deriving (Eq, Show)

-- Alternative representation: a strict mutable unboxed output workspace.
-- The list interface and its allocations are intentional experiment costs;
-- this is not yet a packed input or a zero-allocation kernel.
packedBounds :: [(Double, Double)] -> Double -> Either NumericError [Double]
packedBounds pairs exit
    | any nonFinite values = Left NonFinite
    | any (< 0) values = Left Negative
    | otherwise = runST $ do
        buffer <- newArray (0, length pairs) exit :: ST s (STUArray s Int Double)
        let go _ [] = Right <$> getElems buffer
            go i ((cap, budget) : rest) = do
                next <- readArray buffer (i + 1)
                let reachable = next + budget
                if nonFinite reachable
                    then pure (Left Overflow)
                    else do
                        writeArray buffer i (min cap reachable)
                        go (i - 1) rest
        go (length pairs - 1) (reverse pairs)
  where
    values = exit : concatMap (\(cap, budget) -> [cap, budget]) pairs
    nonFinite x = isNaN x || isInfinite x
