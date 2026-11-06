{-# LANGUAGE OverloadedStrings #-}
-- Klipper heater configuration conventions around the sampled service.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.Heater (Configuration, configuration, begin) where

import Data.Text (Text)
import Fleetholm.Config.Klipper qualified as Config
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Field
import Fleetholm.Mechanics (Quantity, Time, inSeconds, seconds)
import Fleetholm.Runtime.Thermal.Control qualified as C
import Fleetholm.Runtime.Thermal.Heater qualified as H
import Fleetholm.Runtime.Thermal.Output qualified as O
import Fleetholm.Runtime.Thermal.Types qualified as T

data Configuration = Configuration !H.Settings !H.Regulation !O.OutputPolicy
data Algorithm = PID !Double !Double !Double | Watermark !Double

-- The sensor supplies its report period and the initial observation. Pin
-- configuration and sensor conversion are separate from this service setup.
-- Inhibition policy is explicit: reproducing upstream coalescing and forcing
-- a zero-output update are different, already-supported output policies.
configuration :: O.InhibitPolicy -> Quantity Time Double -> Text -> Config.Document -> Report Configuration
configuration inhibition reportPeriod name document = case runValidation (period *> fields) of
    Report warnings (Left problems) -> Report warnings (Left problems)
    Report warnings (Right inputs) -> case runValidation (assemble inputs) of
        Report notices result -> Report (warnings <> notices) result
  where
    at = sectionLocation document name
    fieldAt = optionLocation document name
    number = decimalField document name
    period | T.finite delay && delay > 0 = pure ()
           | otherwise = failure at "sensor-report-period" "sensor report period must be finite and positive"
    fields = (,,,,) <$> number "min_temp" (>= (-273.15)) Nothing
        <*> number "max_temp" (>= (-273.15)) Nothing
        <*> number "max_power" (\value -> value > 0 && value <= 1) (Just 1)
        <*> number "smooth_time" (> 0) (Just 1)
        <*> algorithm
    algorithm = case Config.option name "control" document of
        Nothing -> missingField document name "control"
        Just (Located loc value) -> case value of
            "pid" -> PID <$> number "pid_Kp" (>= 0) Nothing
                <*> number "pid_Ki" (>= 0) Nothing <*> number "pid_Kd" (>= 0) Nothing
            "watermark" -> Watermark <$> number "max_delta" (> 0) (Just 2)
            _ -> failure loc "heater-control" "expected pid or watermark"
    assemble (low,high,power,smooth,control) = case (T.temperature low,T.temperature high,T.powerLimit power) of
        (Just lower,Just upper,Just limit) -> Configuration
            <$> H.settings at lower upper (seconds smooth)
            <*> regulation limit smooth control
            <*> O.outputPolicy at (O.PolicySpec limit delay 3 (3*delay + 0.001) 0.05 inhibition)
        _ -> failure at "heater-values" "heater values cannot be represented"
    delay = inSeconds reportPeriod
    regulation limit smooth (PID kp ki kd) = H.PID
        <$> C.pid (fieldAt "control") (C.PIDSpec (kp/255) (ki/255) (kd/255) limit smooth)
        <*> H.settling (fieldAt "control") 1 0.1
    regulation limit _ (Watermark band) = H.Relay <$> C.relay (fieldAt "max_delta") limit band

begin :: Configuration -> T.Sample -> Either H.Problem H.Heater
begin (Configuration settings control output) = H.begin settings control output
