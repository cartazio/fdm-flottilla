{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module ADC (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.ADC qualified as A
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.PWM qualified as PWM
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Mechanics
import Fleetholm.Runtime.Thermal.Control qualified as Control
import Fleetholm.Runtime.Thermal.Heater qualified as Heater
import Fleetholm.Runtime.Thermal.Output qualified as Output
import Fleetholm.Runtime.Thermal.Thermistor qualified as T
import Fleetholm.Runtime.Thermal.Types qualified as Thermal

data Device
data Sensor
data Bed
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
just :: Maybe a -> IO a
just = maybe (fail "invalid test fixture") pure
validated :: Validate a -> IO a
validated value = case runValidation value of Report _ result -> right result
wordsOf :: [Word32] -> B.ByteString
wordsOf = B.concat . map (W.encodeWord32 W.NativeBits)

run :: IO ()
run = do
    fixture <- B.readFile "test/fixtures/protocol/adc-dictionary.json"
    dictionary <- right (D.parse fixture)
    let spec = A.Spec (seconds 0.001) 8 (seconds 0.3) 1 (0,32760) 4
        setup format = do
            parameters <- right (A.parameters dictionary format)
            pure (A.input 7 parameters :: A.Input Sensor Device)
    legacy <- setup A.Legacy
    batched <- setup A.Batched
    sampling <- right (A.sampling legacy spec)
    batch <- right (A.sampling batched spec { A.samplesPerReport = 3 })
    pin <- right (Pin.resolve dictionary "PA1")
    check "ADC setup uses the assigned pin and object" (A.encodeSetup legacy pin == wordsOf [60,7,1])
    check "legacy ADC start retains raw bounds and period/count meanings"
        (A.encodeStart sampling (C.wireTick 3600000) == wordsOf [61,7,3600000,12000,8,3600000,0,32760,4])
    check "batched ADC start requests bytes, not a sample count"
        (A.encodeStart batch (C.wireTick 3600000) == wordsOf [62,7,3600000,12000,8,3600000,6,0,32760,4])
    check "disable sends zero sample count with complete schema padding"
        (A.encodeDisable batched == wordsOf [62,7,0,0,0,0,0,0,0,0])
    report <- right (A.decode sampling (wordsOf [63,7,7200000,31289]))
    observations <- right (A.observations (C.tick 7200000) report)
    let ambientObservation = NE.head observations
    check "legacy report refers to the preceding sample period"
        (C.tickCount (A.nominalStart ambientObservation) == 3600000 && A.rawSum ambientObservation == 31289)
    -- Three distinct little-endian sums; a one-pair decoder loses data here.
    let payload = B.pack [6,1,0,0,1,248,127]
        next = 4294967296 + 12000000
    packed <- right (A.decode batch (wordsOf [64,7,12000000] <> payload))
    decoded <- right (A.observations (C.tick next) packed)
    check "all batched sums survive decoding across a clock wrap"
        (map A.rawSum (NE.toList decoded) == [1,256,32760]
         && map (C.tickCount . A.nominalStart) (NE.toList decoded) == [next-10800000,next-7200000,next-3600000])
    check "an unrelated resolved clock cannot timestamp a report" $ case A.observations (C.tick (next+1)) packed of
        Left (A.ClockMismatch _ _) -> True
        _ -> False
    forM_ [B.pack [0],B.pack [3,1,0,2],B.pack [6,1,0],payload <> B.singleton 0] $ \bad ->
        check "malformed sample buffers are rejected" $ case A.decode batch (wordsOf [64,7,12000000] <> bad) of
            Left _ -> True
            Right _ -> False
    forM_ [[63,8,7200000,31289],[63,7,7200000,32761],[64,7,7200000,31289]] $ \bad ->
        check "object, sum range and response schema are checked" $ case A.decode sampling (wordsOf bad) of
            Left _ -> True
            Right _ -> False
    forM_ [spec { A.sampleCount = 0 },spec { A.sampleCount = 17 },spec { A.samplesPerReport = 2 }
          ,spec { A.reportPeriod = seconds 0 },spec { A.samplePeriod = seconds 0 }
          ,spec { A.sumBounds = (100,99) }] $ \bad ->
        check "invalid sampling plans do not reach firmware" $ case A.sampling legacy bad of
            Left _ -> True
            Right _ -> False
    forM_ [1..24] $ \count -> do
        plan <- right (A.sampling batched spec { A.samplesPerReport = count })
        let sums = [fromIntegral n*911 | n <- [1..count]] :: [Word32]
            buffer = B.pack (fromIntegral (2*count) : concatMap (\n -> [fromIntegral n,fromIntegral (n `div` 256)]) sums)
        parsed <- right (A.decode plan (wordsOf [64,7,100000000] <> buffer))
        values <- right (A.observations (C.tick 100000000) parsed)
        shifted <- right (A.observations (C.tick (100000000+4294967296)) parsed)
        check "every supported batch size retains all sums and shifts only clock coordinates"
            (map (fromIntegral . A.rawSum) (NE.toList values) == sums
             && NE.zipWith (\a b -> C.tickCount (A.nominalStart b)-C.tickCount (A.nominalStart a)) values shifted
                == fmap (const 4294967296) values)
    let alter old new = right (D.parse (Text.encodeUtf8 (Text.replace old new (Text.decodeUtf8 fixture))))
    missingScale <- alter "\"ADC_MAX\": 4095," ""
    check "ADC scaling requires an identified maximum" $ case A.parameters missingScale A.Legacy of
        Left A.MissingScale -> True
        _ -> False
    wrongSchema <- alter "analog_in_state oid=%c next_clock=%u value=%hu" "analog_in_state oid=%c next_clock=%u value=%u"
    check "a response with a different field schema is not silently accepted" $ case A.parameters wrongSchema A.Legacy of
        Left (A.Dictionary (D.MissingResponse _)) -> True
        _ -> False
    nominal <- just (Thermal.temperature 25)
    resistance <- just (T.resistance 100000)
    beta <- just (T.beta 3950)
    curve <- right (T.calibration nominal resistance beta)
    pullup <- just (T.resistance 4700)
    inline <- just (T.resistance 0)
    divider <- right (T.divider pullup inline)
    exactAmbient <- right (T.convert divider curve (100000/104700))
    check "reference resistance reproduces calibration temperature" (abs (Thermal.celsius exactAmbient-25) < 1e-10)
    temperature <- right (T.convert divider curve (A.ratio ambientObservation))
    check "12-bit eight-sample quantization is separate from physical accuracy"
        (abs (Thermal.celsius temperature-25) < 0.01)
    forM_ [0,1,-0.01,1.01] $ \bad -> check "open, short and invalid voltage ratios are explicit faults" $
        case T.convert divider curve bad of Left _ -> True; Right _ -> False
    warmer <- right (T.convert divider curve (1/2))
    check "NTC divider temperature rises as its resistance falls" (Thermal.celsius warmer > Thermal.celsius temperature)
    -- An independent forward beta equation generates divider observations.
    -- Exercise ordinary printer temperatures and a nonzero inline resistor.
    series <- just (T.resistance 100)
    withSeries <- right (T.divider pullup series)
    forM_ [0,25,60,100,180,220,260 :: Double] $ \expected -> do
        let sensorOhms = 100000 * exp (3950*(1/(expected+273.15)-1/298.15))
            voltage = (sensorOhms+100)/(4700+sensorOhms+100)
        actual <- right (T.convert withSeries curve (toRational voltage))
        check "beta conversion agrees with independently generated divider observations"
            (abs (Thermal.celsius actual-expected) < 1e-9)
    let here = Span (Source "adc.cfg" 1) 1 1
        declaration name pinName = Image.AnalogInput (Located here name) (Located here pinName) A.Batched
        compile :: Image.Build Device a -> Report (Image.Image Device a)
        compile = Image.compile here dictionary Stepper.RoundUpNominal (Config.identity 18)
        bindings :: Image.Build Device (A.Input Sensor Device)
        bindings = Image.analogInput (declaration "bed_sensor" "PA1")
    image <- case compile bindings of Report _ result -> right result
    check "analog inputs join the common object image and disable on attachment"
        (A.number (Image.bindings image) == 0 && length (Image.creation image) == 3
         && map W.payloadBytes (Image.restart image) == [wordsOf [62,0,0,0,0,0,0,0,0,0]])
    let conflicting = compile ((,) <$> bindings <*> Image.analogInput (declaration "other_sensor" "PA1"))
    check "analog inputs use shared pin ownership"
        (length (filter (== "pin-conflict") (map diagnosticCode (reportDiagnostics conflicting))) == 2)
    heating dictionary ambientObservation temperature
    putStrLn "ADC: schemas, batches, timestamps, thermistor conversion and sensor-to-heater PWM passed"

-- The clock correspondence is supplied by this fixture, not inferred by the
-- ADC codec. Production ownership must establish it from device observations.
heating :: D.Dictionary -> A.Observation Sensor Device -> Thermal.Temperature -> IO ()
heating dictionary observation measured = do
    rate <- right (D.clockRate dictionary)
    parameters <- right (PWM.parameters dictionary PWM.Hardware Pin.ActiveHigh (seconds 0.1) (seconds 3))
    let output = PWM.output 8 parameters :: PWM.Output Bed Device
    lower <- just (Thermal.temperature 0)
    upper <- just (Thermal.temperature 120)
    target <- just (Thermal.temperature 60)
    let here = Span (Source "adc.cfg" 1) 1 1
    settings <- validated (Heater.settings here lower upper (seconds 1))
    limit <- just (Thermal.powerLimit 1)
    relay <- validated (Control.relay here limit 2)
    policy <- validated (Output.outputPolicy here (Output.PolicySpec limit 0.1 3 0.301 0.05 Output.EmitInhibited))
    let relation = C.clock (C.printTime (seconds 0)) (C.tickPosition 0) rate
        samplePosition = C.tickPosition (fromInteger (C.tickCount (A.nominalStart observation)))
        sampleSeconds = inSeconds (C.timeCoordinate (C.fromTicks relation samplePosition))
    at <- just (Thermal.sampleTime (fromRational sampleSeconds))
    heater <- right (Heater.begin settings (Heater.Relay relay) policy (Thermal.Sample Thermal.epoch measured))
        >>= right . Heater.setTarget (Heater.Temperature target)
    (update,_) <- right (Heater.observe (Output.PermitUntil at) (Thermal.Sample at measured) heater)
    scheduled <- just update
    let time = C.printTime (seconds (toRational (Thermal.timeSeconds (Output.scheduledAt scheduled))))
        tick = C.lowWord (C.truncateTick (C.toTicks relation time))
    check "decoded ADC temperature drives the scheduled heater output"
        (PWM.encode output tick (Output.scheduledDuty scheduled) == wordsOf [54,8,4800000,255])
