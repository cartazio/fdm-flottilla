{-# LANGUAGE OverloadedStrings #-}
-- Klipper pin/stepper syntax elaboration; driver capability selection is separate.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.Stepper (stepper) where

import Data.Char (isSpace)
import Data.Text (Text)
import Data.Text qualified as T
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Config.Klipper qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Field
import Fleetholm.Host.Configuration.Number qualified as Number
import Fleetholm.Mechanics

-- The caller identifies this MCU and supplies the driver's nominal default.
-- Missing pin qualifiers mean Klipper's default chip "mcu", not the caller's
-- current chip. Step and direction must both resolve to the selected MCU.
stepper :: Text -> Quantity Time Rational -> Text -> C.Document -> Report Image.Stepper
stepper chip defaultPulse name document = runValidation $
    make <$> pin "step_pin" <*> pin "dir_pin" <*> width
  where
    origin = sectionLocation document name
    make (step,invertedStep) (direction,invertedDirection) pulse =
        Image.Stepper (Located origin name) step direction
            (if invertedStep then Stepper.Falling else Stepper.Rising)
            (if invertedDirection then Image.Reversed else Image.Normal) pulse
    pin key = case C.option name key document of
        Nothing -> missingField document name key
        Just (Located at input) ->
            let stripped = T.strip input
                (inverted,rest) = case T.stripPrefix "!" stripped of
                    Nothing -> (False,stripped)
                    Just value -> (True,T.strip value)
                selected = case T.splitOn ":" rest of
                    [pad] -> Just ("mcu",T.strip pad)
                    [device,pad] -> Just (T.strip device,T.strip pad)
                    _ -> Nothing
                valid pad = not (T.null pad) && not (T.any (\c -> isSpace c || c `elem` ("^~!:" :: String)) pad)
            in case selected of
                Just (device,pad) | valid pad ->
                    if device == chip then pure (Located at pad,inverted)
                        else failure at "stepper-device" ("pin belongs to MCU " <> device <> "; compiling MCU " <> chip)
                _ -> failure at "stepper-pin-syntax" "expected [!] [mcu_name:] pin_name"
    width = case C.option name "step_pulse_duration" document of
        Nothing -> duration origin defaultPulse
        Just (Located at input) -> case Number.rational input of
            Just value -> duration at (seconds value)
            Nothing -> failure at "stepper-pulse-width" "step_pulse_duration must be a decimal number of seconds"
    duration at value
        | value >= seconds 0 && value <= seconds (1/1000) = pure (Located at value)
        | otherwise = failure at "stepper-pulse-width" "step_pulse_duration must lie between zero and one millisecond"
