{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module ConfigurationImage (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Diagnostic
import Fleetholm.Config.Klipper qualified as SourceConfig
import Fleetholm.Host.Configuration.Stepper qualified as Frontend
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as Steps

data Device
data LinearAxis
data RotaryAxis

at :: Int -> Span
at line = Span (Source "actuators.cfg" line) 1 16
spec :: Int -> T.Text -> T.Text -> T.Text -> Image.Stepper
spec line name step direction = Image.Stepper (Located (at line) name)
    (Located (at (line+1)) step) (Located (at (line+2)) direction)
    Signal.ActiveHigh Image.Normal (Located (at (line+3)) (seconds (2/1000000)))

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
success :: Report a -> IO a
success (Report _ outcome) = right outcome

run :: IO ()
run = do
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    dictionary <- right (Dictionary.parse bytes)
    document <- success (SourceConfig.parse "axis.cfg"
        "[rotary]\nstep_pin: !aux:PA0\ndir_pin: !aux:PA1\nstep_pulse_duration: 0.0000014\n")
    parsed <- success (Frontend.stepper "aux" (seconds (2/1000000)) "rotary" document)
    check "configuration chrome preserves pin polarity and nominal units"
        (locatedValue (Image.stepPin parsed) == "PA0" && Image.stepPolarity parsed == Signal.ActiveLow
            && Image.directionSense parsed == Image.Reversed && locatedValue (Image.pulseWidth parsed) == seconds (14/10000000))
    invalid <- success (SourceConfig.parse "bad-axis.cfg"
        "[motor]\nstep_pin: ^PA0\ndir_pin: remote:PA1\nstep_pulse_duration: -0.000001\n")
    check "independent pin syntax, device and pulse errors accumulate at the frontend"
        (length (reportDiagnostics (Frontend.stepper "mcu" (seconds (2/1000000)) "motor" invalid)) == 3)
    let token = Config.identity 0x12345678
        compile :: Image.Build device a -> Report (Image.Image device a)
        compile = Image.compile (at 1) dictionary Stepper.RoundUpNominal token
        declarations :: Image.Build Device (Image.Binding LinearAxis Device,Image.Binding RotaryAxis Device)
        declarations = (,) <$> Image.stepper (spec 2 "linear" "PA0" "PA1")
            <*> Image.stepper ((spec 6 "rotary" "PA2" "PA3") {Image.directionSense=Image.Reversed})
    image <- success (compile declarations)
    let (linear,rotary) = Image.bindings image
        object = Command.objectIdValue . Image.objectId
    check "heterogeneous actuator bindings retain declaration-order identities"
        (object linear == 0 && object rotary == 1)
    check "image owns allocation, definitions and finalization"
        (length (Image.creation image) == 4 && length (Image.restart image) == 2
            && Image.configurationIdentity image == token)
    tags <- right (Dictionary.stepperTags dictionary)
    let decode schemas binding command = Command.decode schemas (Image.objectId binding) (Image.encode binding command)
    check "normal direction binding preserves forward"
        (decode tags linear (Command.SetDirection Steps.Forward) == Right (Command.SetDirection Steps.Forward,B.empty))
    check "reversed direction binding maps forward to the electrical backward command"
        (decode tags rotary (Command.SetDirection Steps.Forward) == Right (Command.SetDirection Steps.Backward,B.empty))
    let roster = [spec (10+4*i) name (T.pack ("PA" ++ show (2*i))) (T.pack ("PA" ++ show (2*i+1))) |
            (i,name) <- zip [0..5] ["X","Y","Z","A","B","C"]]
    six <- success (compile (traverse Image.stepper roster))
    check "six-channel object compilation has no printer-axis special cases"
        (map object (Image.bindings six) == [0..5] && length (Image.creation six) == 8)
    let aliasBytes = T.encodeUtf8 (T.replace "{ \"PA0\": [0, 16] }"
            "{\"PA0\":[0,16],\"STEP_ALIAS\":3}" (T.decodeUtf8 bytes))
    alias <- right (Dictionary.parse aliasBytes)
    let first = (spec 20 "first" "PA3" "PA7")
            {Image.pulseWidth=Located (at 23) (seconds (14/10000000))}
        second = spec 30 "second" "STEP_ALIAS" "NO_SUCH_PIN"
        failed = Image.compile (at 1) alias Stepper.RoundUpNominal token
            ((,) <$> Image.stepper first <*> Image.stepper second)
        codes = map diagnosticCode (reportDiagnostics failed)
    check "valid pin claims survive another field's error and aliases cannot hide conflicts"
        (length (filter (== "pin-conflict") codes) == 2 && "invalid-pin" `elem` codes)
    check "pulse quantization warnings survive independent errors" ("pulse-rounded" `elem` codes)
    check "invalid image publishes no partial bindings" (case failed of Report _ (Left _) -> True; _ -> False)
    reserved <- right (Dictionary.parse (T.encodeUtf8 (T.replace "\"MCU\": \"synthetic\""
        "\"MCU\":\"synthetic\",\"RESERVE_PINS_USB\":\"PA3\"" (T.decodeUtf8 aliasBytes))))
    let reservedReport = Image.compile (at 1) reserved Stepper.RoundUpNominal token
            (Image.stepper (spec 40 "reserved" "STEP_ALIAS" "PA7"))
    check "firmware reservation applies through an alternate enumeration name"
        ("reserved-pin" `elem` map diagnosticCode (reportDiagnostics reservedReport))
    let duplicate = compile ((,) <$> Image.stepper (spec 50 "same" "PA0" "PA1")
            <*> Image.stepper (spec 60 "same" "PA2" "PA3"))
    check "duplicate declaration labels report both origins"
        (case duplicate of Report _ (Left problems) -> length (filter ((== "duplicate-object") . diagnosticCode) (NE.toList problems)) == 2; _ -> False)
    let tooMany = compile (traverse Image.stepper [spec i (T.pack (show i)) "PA0" "PA1" | i <- [1..256]])
    check "allocation-count overflow is diagnosed before any object identity can wrap"
        (length (filter ((== "object-capacity") . diagnosticCode) (reportDiagnostics tooMany)) == 1)
    configTags <- right (Config.resolve dictionary)
    let uart wiring period = Image.Uart (Located (at 80) "uart") wiring True (Located (at 83) period)
        one = Image.SingleWire (Located (at 81) "PA3")
        two = Image.TwoWire (Located (at 81) "PA3") (Located (at 82) "PA4")
        inspect = map diagnosticCode . reportDiagnostics
    _ <- success (compile (Image.uart (uart one (seconds (1/40000)))))
    twoWire <- success (compile (Image.uart ((uart two (seconds (1/40000))) {Image.uartPullUp=False})))
    check "two-wire setup preserves distinct RX/TX and explicit pull-up choice"
        (case Image.creation twoWire of [_,body,_] -> W.payloadBytes body == B.pack [9,0,3,0,4,130,44]; _ -> False)
    let collision = compile ((,) <$> Image.stepper (spec 90 "motor" "PA3" "PA7")
            <*> Image.uart (uart one (seconds (1/40000))))
    check "UART pin ownership participates in the common object resource check"
        (length (filter (== "pin-conflict") (inspect collision)) == 2)
    let aliased = Image.TwoWire (Located (at 81) "PA3") (Located (at 82) "STEP_ALIAS")
        collidingBus = Image.compile (at 1) alias Stepper.RoundUpNominal token (Image.uart (uart aliased (seconds (1/40000))))
    check "two-wire declaration cannot hide a single physical pad behind aliases"
        (length (filter (== "pin-conflict") (inspect collidingBus)) == 2)
    let invalidBus = uart (Image.TwoWire (Located (at 81) "PA3") (Located (at 82) "MISSING")) (seconds 0)
        invalidImage = compile ((,) <$> Image.stepper (spec 90 "motor" "PA3" "PA7") <*> Image.uart invalidBus)
    check "known UART pin claims survive independent pin and bit-period errors"
        (length (filter (== "pin-conflict") (inspect invalidImage)) == 2
            && "invalid-pin" `elem` inspect invalidImage && "uart-bit-period" `elem` inspect invalidImage)
    forM_ [seconds (-1),seconds 0,seconds (1/24000000)] $ \period ->
        check "nonpositive or sub-tick UART periods are rejected"
            ("uart-bit-period" `elem` inspect (compile (Image.uart (uart one period))))
    check "UART period rounding is reported separately from pulse rounding"
        ("uart-bit-period-rounded" `elem` inspect (compile (Image.uart (uart one (seconds (1/9000))))))
    let reservedBus = Image.compile (at 1) reserved Stepper.RoundUpNominal token (Image.uart (uart one (seconds (1/40000))))
    check "UART honors firmware pin reservations" ("reserved-pin" `elem` inspect reservedBus)
    check "all object families share the label namespace"
        (length (filter (== "duplicate-object") (inspect (compile ((,) <$> Image.stepper (spec 90 "uart" "PA0" "PA1")
            <*> Image.uart (uart one (seconds (1/40000))))))) == 2)
    let firmware constants = right (Dictionary.parse (T.encodeUtf8 (T.replace "\"MCU\": \"synthetic\""
            ("\"MCU\":\"synthetic\"" <> constants) (T.decodeUtf8 bytes))))
        fast = (spec 70 "fast" "PA0" "PA1")
            {Image.pulseWidth=Located (at 73) (seconds (1/10000000)),Image.stepPolarity=Signal.ActiveLow}
        compiledWith target driver = Image.compile (at 1) target Stepper.RoundUpNominal token (Image.stepperWith driver fast)
    modern <- firmware ",\"STEPPER_STEP_BOTH_EDGE\":1"
    legacy <- firmware ",\"STEPPER_BOTH_EDGE\":1"
    setupTag <- right (Stepper.resolve dictionary)
    forM_ [(modern,Signal.SwitchableDriver,Stepper.BothEdges,2,Signal.BothEdgeMode)
          ,(legacy,Signal.SwitchableDriver,Stepper.BothEdges,0,Signal.BothEdgeMode)
          ,(dictionary,Signal.SwitchableDriver,Stepper.Falling,2,Signal.SingleEdgeMode)
          ,(modern,Signal.SingleEdgeDriver,Stepper.Falling,2,Signal.SingleEdgeMode)] $ \(target,driver,mode,ticks,requiredMode) -> do
        selected <- success (compiledWith target driver)
        let binding = Image.bindings selected
        check "binding carries the driver mode paired with compiled MCU setup"
            (Signal.driverMode (Image.signal binding) == requiredMode)
        case Image.creation selected of
            [_,body,_] -> do
                (setup,rest) <- right (Stepper.decode setupTag (Image.objectId binding) (W.payloadBytes body))
                check "selected edge and nominal ticks reach emitted configuration"
                    (Stepper.edge setup == mode && Stepper.pulseTickCount (Stepper.pulse setup) == ticks && B.null rest)
            _ -> fail "unexpected selected signal image layout"
    let legacyCodes = map diagnosticCode (reportDiagnostics (compiledWith legacy Signal.SwitchableDriver))
    check "legacy sentinel is diagnosed without being mislabeled as duration rounding"
        ("legacy-step-pulse" `elem` legacyCodes && "pulse-rounded" `notElem` legacyCodes)
    check "requested both-edge optimization reports its fallback"
        ("step-edge-fallback" `elem` map diagnosticCode (reportDiagnostics (compiledWith dictionary Signal.SwitchableDriver)))
    case Image.creation image of
        allocation:_:_:finalization:[] -> do
            check "allocation count follows the compiled roster"
                (Config.decodeCommand configTags (W.payloadBytes allocation) == Right (Config.AllocateOids 2,B.empty))
            check "caller-supplied identity reaches finalization"
                (Config.decodeCommand configTags (W.payloadBytes finalization) == Right (Config.FinalizeConfig token,B.empty))
        _ -> fail "unexpected configuration image layout"
    putStrLn "configuration image: typed heterogeneous bindings, six channels, polarity, alias conflicts, reservations and retained diagnostics passed"
