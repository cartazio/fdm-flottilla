-- Provisional beta thermistor and resistor-divider calibration.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Thermal.Thermistor
    ( Resistance, resistance, ohms, Beta, beta, betaKelvin
    , Calibration, calibration, Divider, divider, convert, Problem (..)
    ) where

import Fleetholm.Runtime.Thermal.Types (Temperature, temperature, celsius, finite)

-- Nonnegative resistance includes an absent (zero-ohm) inline resistor.
newtype Resistance = Resistance Double deriving (Eq,Show)
resistance :: Double -> Maybe Resistance
resistance value | finite value && value >= 0 = Just (Resistance value)
                 | otherwise = Nothing
ohms :: Resistance -> Double
ohms (Resistance value) = value
-- Beta is a positive temperature interval measured in kelvin, not a Celsius
-- temperature. Its empirical value and useful range come from calibration.
newtype Beta = Beta Double deriving (Eq,Show)
beta :: Double -> Maybe Beta
beta value | finite value && value > 0 = Just (Beta value)
           | otherwise = Nothing
betaKelvin :: Beta -> Double
betaKelvin (Beta value) = value

data Calibration = Calibration !Temperature !Resistance !Beta deriving (Eq,Show)
data Divider = Divider !Resistance !Resistance deriving (Eq,Show)
data Problem = ZeroReferenceResistance | AbsoluteZeroReference | ZeroPullup
    | InvalidRatio !Rational | NonPositiveSensorResistance | OutsideModel deriving (Eq,Show)

calibration :: Temperature -> Resistance -> Beta -> Either Problem Calibration
calibration reference r b
    | ohms r == 0 = Left ZeroReferenceResistance
    | celsius reference <= -273.15 = Left AbsoluteZeroReference
    | otherwise = Right (Calibration reference r b)
divider :: Resistance -> Resistance -> Either Problem Divider
divider pullup inline
    | ohms pullup == 0 = Left ZeroPullup
    | otherwise = Right (Divider pullup inline)

-- Divider topology: pullup to supply, sensor plus inline resistor to ground.
-- q = Vadc/Vsupply. R = pullup*q/(1-q) - inline.
-- 1/T = 1/Tref + log(R/Rref)/B, with absolute temperatures in kelvin.
-- Integer ADC normalization can be exact; the empirical model and arithmetic
-- here are not. Rail readings are faults, not silently clamped temperatures.
convert :: Divider -> Calibration -> Rational -> Either Problem Temperature
convert (Divider pullup inline) (Calibration reference r b) q
    | q <= 0 || q >= 1 = Left (InvalidRatio q)
    | not (finite measured) = Left OutsideModel
    | measured <= 0 = Left NonPositiveSensorResistance
    | not (finite inverse) || inverse <= 0 = Left OutsideModel
    | otherwise = maybe (Left OutsideModel) Right (temperature (1/inverse-273.15))
  where
    measured = ohms pullup * fromRational (q/(1-q)) - ohms inline
    inverse = 1/(celsius reference+273.15) + log (measured/ohms r)/betaKelvin b
