-- Provisional shared IR for the first vertical slice; not the complete host IR.
-- Author: Carter Schonwald
module Fleetholm.IR
    ( XYZE (..), Position, position, coordinates, origin
    , FeedRate, feedRate, millimetersPerSecond
    , Duration, duration, seconds
    , Motion (..), Node (..), Program (..), Segment (..), geometry
    ) where

import Data.Void (Void, absurd)
import Fleetholm.Diagnostic (Located (..))

-- Explicitly the four-axis slice, not a claim that Klipper has only four axes.
data XYZE a = XYZE !a !a !a !a deriving (Eq, Show, Functor, Foldable, Traversable)

instance Applicative XYZE where
    pure a = XYZE a a a a
    XYZE f g h i <*> XYZE a b c d = XYZE (f a) (g b) (h c) (i d)

newtype Position = Position (XYZE Double) deriving (Eq, Show)
newtype FeedRate = FeedRate Double deriving (Eq, Show)
newtype Duration = Duration Double deriving (Eq, Show)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

position :: XYZE Double -> Maybe Position
position xs | all finite xs = Just (Position xs)
            | otherwise = Nothing

coordinates :: Position -> XYZE Double
coordinates (Position xs) = xs

origin :: Position
origin = Position (pure 0)

feedRate :: Double -> Maybe FeedRate
feedRate x | finite x && x > 0 = Just (FeedRate x)
           | otherwise = Nothing

millimetersPerSecond :: FeedRate -> Double
millimetersPerSecond (FeedRate x) = x

duration :: Double -> Maybe Duration
duration x | finite x && x >= 0 = Just (Duration x)
           | otherwise = Nothing

seconds :: Duration -> Double
seconds (Duration x) = x

-- Requested feed, not an already planned velocity profile.
data Motion = Motion { target :: !Position, speed :: !FeedRate } deriving (Eq, Show)
data Node extension
    = Move !Motion | Dwell !Duration | Barrier | Embedded extension
    deriving (Eq, Show, Functor)
newtype Program extension = Program [Located (Node extension)]
    deriving (Eq, Show)

instance Functor Program where
    fmap f (Program nodes) = Program (map (fmap (fmap f)) nodes)

instance Semigroup (Program extension) where
    Program a <> Program b = Program (a <> b)

instance Monoid (Program extension) where
    mempty = Program []

data Segment = Segment !Position !Position deriving (Eq, Show)

-- One deliberately lossy denotation: ordered straight segments. It erases feed,
-- dwell, barriers and source locations; it says nothing about runtime equality.
geometry :: Position -> Program Void -> [Segment]
geometry start (Program nodes) = go start nodes
  where
    go _ [] = []
    go previous (Located _ node : rest) = case node of
        Move motion -> Segment previous (target motion) : go (target motion) rest
        Dwell _ -> go previous rest
        Barrier -> go previous rest
        Embedded impossible -> absurd impossible
