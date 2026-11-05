-- Local derivatives of dimensionless progress with respect to time.
-- Author: Carter Schonwald
module Fleetholm.Reference.TimeLaw
    ( ProgressRate, perSecond, inPerSecond
    , ProgressAcceleration, perSecondSquared, inPerSecondSquared
    , lengthRate, lengthAcceleration
    ) where

import Fleetholm.Mechanics

-- Units, not motion admissibility: reversal, zero rate, and nonzero acceleration
-- at rest are meaningful. The caller supplies the time law and its domain.
newtype ProgressRate = ProgressRate Double deriving (Eq, Show)
newtype ProgressAcceleration = ProgressAcceleration Double deriving (Eq, Show)
perSecond :: Double -> ProgressRate
perSecond = ProgressRate
inPerSecond :: ProgressRate -> Double
inPerSecond (ProgressRate x) = x
perSecondSquared :: Double -> ProgressAcceleration
perSecondSquared = ProgressAcceleration
inPerSecondSquared :: ProgressAcceleration -> Double
inPerSecondSquared (ProgressAcceleration x) = x

lengthRate :: ProgressRate -> Quantity Length Double -> Quantity Speed Double
lengthRate (ProgressRate rate) = millimetresPerSecond . (*rate) . inMillimetres

lengthAcceleration :: ProgressRate -> ProgressAcceleration
                   -> Quantity Length Double -> Quantity Length Double -> Quantity Acceleration Double
lengthAcceleration (ProgressRate rate) (ProgressAcceleration acceleration) first second =
    millimetresPerSecondSquared (inMillimetres first*acceleration + inMillimetres second*rate*rate)
