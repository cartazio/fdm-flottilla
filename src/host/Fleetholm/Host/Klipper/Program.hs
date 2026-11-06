{-# LANGUAGE OverloadedStrings #-}
-- Provisional Klipper source elaboration into motion/modal and service operations.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Program
    ( Operation (..), Request (..), Heater (..), Target (..)
    , FanDemand, fanDemand, fanFraction, prepare, prepareText ) where

import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Numeric.Natural (Natural)
import Fleetholm.Diagnostic
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.GCode.Number qualified as Number
import Fleetholm.IR qualified as IR
import Fleetholm.Motion.Machine (Axis (..))
import Fleetholm.Runtime.Thermal.Types qualified as Thermal

-- This extension describes consumed domain operations, not Haskell control
-- flow. Native IR moves can coexist with embedded prepared G-code and requests.
data Operation = GCode !G.PreparedBlock | Service !Request

-- Selectors are unresolved until supplied with the configured machine and
-- active tool. A selected heater is not evidence of its presence or readiness.
data Heater = ActiveExtruder | Extruder !Natural | Bed | Named !Text deriving (Eq, Show)
data Target = Off | Temperature !Thermal.Temperature deriving (Eq, Show)
data Request
    = SetTarget !Heater !Target
    | SetAndWait !Heater !Thermal.Temperature
    | SetFan !FanDemand
    | Home !(NonEmpty Axis)
    | DisableMotors
    deriving (Eq, Show)

-- Requested fraction, before configured fan limiting/kick-start. Klipper
-- accepts S above 255; retain that request rather than calling it a PWM duty.
newtype FanDemand = FanDemand Double deriving (Eq, Show)
fanDemand :: Double -> Maybe FanDemand
fanDemand value | Thermal.finite value && value >= 0 = Just (FanDemand value)
                | otherwise = Nothing
fanFraction :: FanDemand -> Double
fanFraction (FanDemand value) = value

-- Independent preparation spans the complete file. Modal interpretation,
-- heater limits, homing outcomes and actual execution remain separate stages.
-- SetAndWait resolves the heater once, sets its target, then awaits the service's
-- readiness under its current target/control policy. It neither estimates a
-- duration nor grants extrusion. Off cannot carry a wait in the source lowering.
prepare :: G.Block -> Report (IR.Program Operation)
prepare (G.Block commands) = runValidation (IR.Program <$> traverse elaborate commands)

prepareText :: FilePath -> Text -> Report (IR.Program Operation)
prepareText name input = case G.parseBlock name input of
    Report warnings (Left errors) -> Report warnings (Left errors)
    Report warnings (Right block) -> case prepare block of
        Report notices result -> Report (warnings <> notices) result

elaborate :: G.Command -> Validate (Located (IR.Node Operation))
elaborate command = case G.commandName command of
    "M104" -> checked ["S","T"] (heat False extruder)
    "M109" -> checked ["S","T"] (heat True extruder)
    "M140" -> checked ["S"] (heat False (pure Bed))
    "M190" -> checked ["S"] (heat True (pure Bed))
    "SET_HEATER_TEMPERATURE" -> checked ["HEATER","TARGET"] $
        service <$> (SetTarget <$> (Named <$> requiredName "HEATER") <*> targetParameter "TARGET")
    "M106" -> checked ["S"] $ service . SetFan
        <$> value "S" (FanDemand 1) (\raw -> Number.decimal raw >>= fanDemand . (/255))
    "M107" -> checked [] (pure (service (SetFan (FanDemand 0))))
    "G28" -> checked ["X","Y","Z"] (pure (service (Home axes)))
    "M18" -> checked [] (pure (service DisableMotors))
    "M84" -> checked [] (pure (service DisableMotors))
    _ -> located . GCode <$> fromReport (G.prepareBlock (G.Block [command]))
  where
    span' = G.commandSpan command
    located operation = Located span' (IR.Embedded operation)
    service = located . Service
    parameter name = find ((== name) . G.parameterName) (reverse (G.parameters command))
    value :: Text -> a -> (Text -> Maybe a) -> Validate a
    value name fallback parse = case parameter name of
        Nothing -> pure fallback
        Just field -> maybe
            (failure (G.parameterSpan field) "invalid-number" (name <> " has an invalid numeric value or range"))
            pure (parse (G.parameterValue field))
    targetParameter name = value name Off $ \raw -> do
        degrees <- Number.decimal raw
        if degrees == 0 then Just Off else Temperature <$> Thermal.temperature degrees
    extruder = value "T" ActiveExtruder $ \raw -> do
        index <- Number.integer raw
        if index < 0 then Nothing else Just (Extruder (fromInteger index))
    heat wait heater = (\selected target -> service (case target of
        Temperature degrees | wait -> SetAndWait selected degrees
        _ -> SetTarget selected target))
        <$> heater <*> targetParameter "S"
    axes = case [axis | (name,axis) <- [("X",X),("Y",Y),("Z",Z)], has name] of
        [] -> X :| [Y,Z]
        axis:rest -> axis :| rest
    has name = case parameter name of Just _ -> True; Nothing -> False
    requiredName name = case parameter name of
        Just field | not (Text.null (G.parameterValue field)) -> pure (G.parameterValue field)
        _ -> failure span' "missing-parameter" (name <> " requires a nonempty name")
    checked allowed action = unused allowed *> action
    unused allowed = foldr (*>) (pure ())
        [warning (G.parameterSpan field) "unused-word" (G.parameterName field <> " is ignored by this command")
        | field <- G.parameters command,G.parameterName field `notElem` allowed]
