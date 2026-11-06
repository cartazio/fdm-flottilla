-- Normalized on-time fraction, independent of its thermal or motor use.
-- Author: Carter Schonwald
module Fleetholm.Duty (Duty, duty, dutyFraction, off) where

newtype Duty = Duty Double deriving (Eq, Show)

duty :: Double -> Maybe Duty
duty value | not (isNaN value || isInfinite value) && value >= 0 && value <= 1 = Just (Duty value)
           | otherwise = Nothing

dutyFraction :: Duty -> Double
dutyFraction (Duty value) = value

off :: Duty
off = Duty 0
