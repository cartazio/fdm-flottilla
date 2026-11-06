{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module PWM (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.PWM qualified as P
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Config.Klipper qualified as SourceConfig
import Fleetholm.Diagnostic
import Fleetholm.Duty qualified as Duty
import Fleetholm.Mechanics
import Fleetholm.Host.Configuration.Heater qualified as HeaterConfig
import Fleetholm.Runtime.Thermal.Heater qualified as Heater
import Fleetholm.Runtime.Thermal.Output qualified as ThermalOutput
import Fleetholm.Runtime.Thermal.Types qualified as Thermal

data Device
data Hotend
data Bed
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
success :: Report a -> IO a
success (Report _ result) = right result
here :: Span
here = Span (Source "pwm.cfg" 1) 1 1
level :: Double -> IO Duty.Duty
level = maybe (fail "duty fixture") pure . Duty.duty
fields :: Int -> B.ByteString -> IO [Word32]
fields count bytes = do
    (tag,rest) <- right (W.decodeInt32 bytes)
    (values,trailing) <- wordsOf count rest
    check "PWM command has no unaccounted trailing bytes" (B.null trailing)
    pure (fromIntegral tag:values)
  where
    wordsOf 0 input = pure ([],input)
    wordsOf n input = do
        (value,next) <- right (W.decodeWord32 input)
        (values,rest) <- wordsOf (n-1) next
        pure (value:values,rest)

run :: IO ()
run = do
    bytes <- B.readFile "test/fixtures/protocol/pwm-dictionary.json"
    dictionary <- right (D.parse bytes)
    pin <- right (Pin.resolve dictionary "PA2")
    forM_ [P.Software,P.Hardware] $ \mode -> forM_ [Pin.ActiveHigh,Pin.ActiveLow] $ \polarity -> do
        parameters <- right (P.parameters dictionary mode polarity (seconds 0.1) (seconds 3))
        let output = P.output 7 parameters :: P.Output Hotend Device
            inactive = if polarity == Pin.ActiveLow then 1 else 0
            maximumValue = if mode == P.Software then 1200000 else 255 :: Word32
        setup <- traverse (fields (if mode == P.Software then 5 else 6)) (take 1 (P.encodeSetup output pin))
        check "PWM setup selects inactive startup/default levels and a watchdog"
            (setup == [if mode == P.Software then [50,7,2,inactive,inactive,36000000]
                else [53,7,2,1200000,inactive*255,inactive*255,36000000]])
        case drop 1 (P.encodeSetup output pin) of
            [cycleCommand] -> check "software PWM configures its period" . (== [51,7,1200000]) =<< fields 2 cycleCommand
            [] -> check "hardware PWM period belongs to config_pwm_out" (mode == P.Hardware)
            _ -> fail "unexpected PWM setup sequence"
        forM_ [0,0.25,0.5,1] $ \fraction -> do
            duty <- level fraction
            let adjusted = if polarity == Pin.ActiveLow then 1-fraction else fraction
                expected = floor (adjusted * fromIntegral maximumValue + 0.5)
            encoded <- fields 3 (P.encode output (Clock.wireTick 5000000) duty)
            check "duty scaling, polarity and scheduled clock reach the wire"
                (encoded == [if mode == P.Software then 52 else 54,7,5000000,expected])
    let spec name pinName mode polarity = Image.PWM (Located here name) (Located here pinName)
            mode polarity (Located here (seconds 0.1)) (Located here (seconds 3))
        resetAt = Clock.wireTick 5000000
        declarations :: Image.Build Device (P.Output Hotend Device,P.Output Bed Device)
        declarations = (,) <$> Image.pwm (spec "hotend" "PA2" P.Software Pin.ActiveHigh) resetAt
            <*> Image.pwm (spec "bed" "PA3" P.Hardware Pin.ActiveLow) resetAt
        compile = Image.compile here dictionary Stepper.RoundUpNominal (Config.identity 17)
    image <- success (compile declarations)
    let (hotend,bed) = Image.bindings image
    check "PWM bindings retain image-assigned identities" (P.number hotend == 0 && P.number bed == 1)
    check "PWM objects participate in allocation and finalization" (length (Image.creation image) == 4)
    resets <- traverse (fields 3 . W.payloadBytes) (Image.restart image)
    check "restart uses an explicit scheduled clock and each output's inactive level"
        (resets == [[52,0,5000000,0],[54,1,5000000,255]])
    configuration <- success (SourceConfig.parse "pwm-heater.cfg"
        "[heater_bed]\nmin_temp: 0\nmax_temp: 120\ncontrol: watermark\n")
        >>= success . HeaterConfig.configuration ThermalOutput.EmitInhibited (seconds 0.1) "heater_bed"
    ambient <- maybe (fail "temperature fixture") pure (Thermal.temperature 25)
    target <- maybe (fail "target fixture") pure (Thermal.temperature 60)
    sampledAt <- maybe (fail "time fixture") pure (Thermal.sampleTime 1)
    heater <- right (HeaterConfig.begin configuration (Thermal.Sample Thermal.epoch ambient))
        >>= right . Heater.setTarget (Heater.Temperature target)
    (update,_) <- right (Heater.observe (ThermalOutput.PermitUntil sampledAt) (Thermal.Sample sampledAt ambient) heater)
    scheduled <- maybe (fail "expected a scheduled heater output") pure update
    -- This fixture explicitly places sensor times in the selected print-time
    -- domain. A real sensor owner must supply that correspondence.
    rate <- right (D.clockRate dictionary)
    let relation = Clock.clock (Clock.printTime (seconds 0)) (Clock.tickPosition 1000000) rate
        at = Clock.printTime (seconds (toRational (Thermal.timeSeconds (ThermalOutput.scheduledAt scheduled))))
        tick = Clock.lowWord (Clock.truncateTick (Clock.toTicks relation at))
    physical <- fields 3 (P.encode bed tick (ThermalOutput.scheduledDuty scheduled))
    check "configured heater regulation reaches an inverted hardware PWM command at its mapped clock"
        (physical == [54,1,14200000,0])
    let conflicting = compile ((,) <$> Image.pwm (spec "a" "PA2" P.Software Pin.ActiveHigh) resetAt
            <*> Image.pwm (spec "b" "HEATER_ALIAS" P.Hardware Pin.ActiveHigh) resetAt)
    check "PWM pin ownership is checked with the existing image inventory"
        (length (filter (== "pin-conflict") (map diagnosticCode (reportDiagnostics conflicting))) == 2)
    let alter old new = right (D.parse (Text.encodeUtf8 (Text.replace old new (Text.decodeUtf8 bytes))))
    noScale <- alter "\"PWM_MAX\": 255," ""
    check "software PWM does not depend on hardware PWM scale" $ case P.parameters noScale P.Software Pin.ActiveHigh (seconds 0.1) (seconds 3) of
        Right _ -> True
        _ -> False
    check "hardware PWM requires an identified scale" $ case P.parameters noScale P.Hardware Pin.ActiveHigh (seconds 0.1) (seconds 3) of
        Left P.MissingHardwareScale -> True
        _ -> False
    forM_ [0,65536 :: Word32] $ \invalid -> do
        badScale <- alter "\"PWM_MAX\": 255" ("\"PWM_MAX\": " <> Text.pack (show invalid))
        check "hardware scale fits its nonzero uint16 firmware field" $ case P.parameters badScale P.Hardware Pin.ActiveHigh (seconds 0.1) (seconds 3) of
            Left (P.InvalidHardwareScale actual) -> actual == invalid
            _ -> False
    wrongSchema <- alter "queue_pwm_out oid=%c clock=%u value=%hu" "queue_pwm_out oid=%c clock=%u value=%u"
    check "full firmware schemas select the PWM codec" $ case P.parameters wrongSchema P.Hardware Pin.ActiveHigh (seconds 0.1) (seconds 3) of
        Left (P.Dictionary (D.MissingCommand _)) -> True
        _ -> False
    check "a positive watchdog cannot quantize to disabled" $ case P.parameters dictionary P.Software Pin.ActiveHigh (seconds 0.1) (seconds (1/24000000)) of
        Left (P.InvalidMaximumDuration _) -> True
        _ -> False
    putStrLn "PWM: software/hardware schemas, duty quantization, polarity, watchdogs, image ownership and scheduled restart passed"
