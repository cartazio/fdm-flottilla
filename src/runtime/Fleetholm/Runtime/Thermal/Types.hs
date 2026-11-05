-- Provisional thermal vocabulary; not a device/session clock model.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Thermal.Types
    ( Temperature, temperature, celsius
    , SampleTime, sampleTime, timeSeconds, epoch, Sample (..)
    , PowerLimit, powerLimit, maximumPower, Duty, duty, dutyFraction, off
    , Fault (..), finite
    ) where

newtype Temperature = Temperature Double deriving (Eq, Show)
-- Sensor observations and scheduled output in the same selected time domain.
-- Host-clock conversion and cross-device identity are outside this experiment.
newtype SampleTime = SampleTime Double deriving (Eq, Ord, Show)
newtype PowerLimit = PowerLimit Double deriving (Eq, Show)
newtype Duty = Duty Double deriving (Eq, Show)

data Sample = Sample
    { sampleAt :: !SampleTime, sampleTemperature :: !Temperature }
    deriving (Eq, Show)

data Fault = TimeDidNotAdvance | NumericalOverflow | DemandExceedsLimit
    deriving (Eq, Show)

finite :: Double -> Bool
finite x = not (isNaN x || isInfinite x)

temperature :: Double -> Maybe Temperature
temperature x | finite x && x >= -273.15 = Just (Temperature x)
              | otherwise = Nothing

celsius :: Temperature -> Double
celsius (Temperature x) = x

sampleTime :: Double -> Maybe SampleTime
sampleTime x | finite x && x >= 0 = Just (SampleTime x)
             | otherwise = Nothing

timeSeconds :: SampleTime -> Double
timeSeconds (SampleTime x) = x

epoch :: SampleTime
epoch = SampleTime 0

powerLimit :: Double -> Maybe PowerLimit
powerLimit x | finite x && x > 0 && x <= 1 = Just (PowerLimit x)
             | otherwise = Nothing

maximumPower :: PowerLimit -> Double
maximumPower (PowerLimit x) = x

duty :: Double -> Maybe Duty
duty x | finite x && x >= 0 && x <= 1 = Just (Duty x)
       | otherwise = Nothing

dutyFraction :: Duty -> Double
dutyFraction (Duty x) = x

off :: Duty
off = Duty 0
