{-# LANGUAGE OverloadedStrings #-}
-- One publisher, one move pool, independently arriving sensor observations.
-- Author: Carter Schonwald
module ReactivePublication (Pool, Metadata, run) where

import Control.Monad.IO.Class (liftIO)
import Control.Monad (unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.ADC qualified as ADC
import Fleetholm.Backend.Klipper.PWM qualified as PWM
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.StepperCommand qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Reservation qualified as Receipt
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Reservation qualified as R
import Fleetholm.Runtime.Thermal.Control qualified as Control
import Fleetholm.Runtime.Thermal.Heater qualified as Heater
import Fleetholm.Runtime.Thermal.Output qualified as Output
import Fleetholm.Runtime.Thermal.Thermistor qualified as Thermistor
import Fleetholm.Runtime.Thermal.Types qualified as Thermal
import Fleetholm.Runtime.Transport.Handle qualified as Port
import PWMAdmission qualified

data Pool
type Metadata = Either Configure.Attempt [R.Ticket Pool]
data State device = State
    { pool :: !(R.State Pool device), heater :: !(Maybe Heater.Heater), reports :: !Int
    , peak :: !Int, duties :: ![Double], finished :: !Bool, fault :: !(Maybe String) }
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
check :: String -> Bool -> IO ()
check message ok = unless ok (fail message)
wordsOf :: [Word32] -> B.ByteString
wordsOf = B.concat . map (W.encodeWord32 W.NativeBits)

run :: ADC.Input sensor device -> PWM.Output actuator device -> Image.Binding motor device
    -> Connection.Session link device Metadata -> Port.Transport link ()
run input output motor connection = do
    plan <- liftIO (right (ADC.sampling input (ADC.Spec (seconds 0.001) 8 (seconds 0.3) 1 (0,32760) 4)))
    empty <- liftIO (right (R.start 2 (C.tick 0)))
    -- The one-pulse fixture releases the queued motion record at 1.5 seconds.
    -- A PWM update will occupy the other slot before then.
    (motionTicket,reserved) <- liftIO (right (R.reserve (R.ByTime (C.tick 18000000)) empty))
    steps <- liftIO (right (Compression.run 6000000 1 0))
    motion <- liftIO (right (W.payload (Image.encode motor (Stepper.ResetClock (C.wireTick 12000000))
        <> Image.encode motor (Stepper.QueueSteps steps))))
    start <- liftIO (right (W.payload (ADC.encodeStart plan (C.wireTick 12000000))))
    stop <- liftIO (right (W.payload (ADC.encodeDisable input <> wordsOf [12])))
    (settings,regulation,policy,divider,curve,target) <- liftIO thermal
    now <- Port.now
    let initial = State reserved Nothing 0 1 [] False Nothing
        queue = Outbox.enqueue motion [] (Right [motionTicket]) (Outbox.enqueue start [] (Right []) Outbox.empty)
        handlers = Run.Handlers
            { Run.onTime = \_ state -> pure state
            , Run.onNotice = \_ notice state -> case fault state of
                Just _ -> pure state
                Nothing -> case notice of
                    Connection.LinkNotice linkNotice -> case Receipt.observe (either (const []) id) linkNotice (pool state) of
                        Left problem -> pure state {fault=Just (show problem)}
                        Right (_,updated) -> pure state {pool=updated}
                    Connection.Unparsed bytes -> case ADC.decode plan bytes of
                        Right report -> case consume settings regulation policy divider curve target report state of
                            Left problem -> pure state {fault=Just problem}
                            Right (scheduled,next) -> do
                                updated <- maybe (pure next) (enqueue next) scheduled
                                if reports updated == 4 then Publish.enqueue stop [] (Right []) >> pure updated else pure updated
                        Left (ADC.WrongTag _) | bytes == wordsOf [13,0,30000000] -> pure state {finished=True}
                        Left (ADC.WrongTag _) -> pure state
                        Left problem -> pure state {fault=Just (show problem)}
                    _ -> pure state
            , Run.applicationWake = const Nothing
            , Run.applicationResult = \state -> maybe (Right (finished state)) Left (fault state) }
    publisher <- liftIO (right (Publish.begin Publish.Processed now queue connection))
    outcome <- Run.reactive handlers (Run.Options (C.after (seconds 3) now) Replay.Contiguous)
        (const (pure ())) initial publisher
    case outcome of
        Run.Completed () (state,settled) -> do
            liftIO $ do
                check "motion and heater output share both available move slots" (peak state == 2)
                check "reports produce heater-on then heater-off on the same publisher" (reports state == 4 && duties state == [1,0])
                check "processing and observed clock passage retire every shared reservation" (R.available (pool state) == 2)
            next <- liftIO (maybe (fail "reactive publisher did not release") pure (Publish.release settled))
            PWMAdmission.publication output (pool state) (Right . pure) next
            timerCompletion next
        Run.Stopped problem _ -> liftIO (fail (show problem))
    liftIO (putStrLn "reactive publication: ADC, sampled heater, motion and PWM share one connection and a two-slot pool")
  where
    enqueue state scheduled = do
        let at = C.tick (floor (Thermal.timeSeconds (Output.scheduledAt scheduled)*12000000))
        case R.reserve (R.ByTime at) (pool state) of
            Left problem -> pure state {fault=Just (show problem)}
            Right (ticket,next) -> case W.payload (PWM.encode output (C.lowWord at) (Output.scheduledDuty scheduled)) of
                Left problem -> pure state {fault=Just (show problem)}
                Right body -> do
                    Publish.enqueue body [] (Right [ticket])
                    pure state {pool=next,peak=max (peak state) (2-R.available next)
                        ,duties=duties state ++ [Thermal.dutyFraction (Output.scheduledDuty scheduled)]}

consume :: Heater.Settings -> Heater.Regulation -> Output.OutputPolicy -> Thermistor.Divider
    -> Thermistor.Calibration -> Thermal.Temperature -> ADC.Report sensor device -> State device
    -> Either String (Maybe Output.Scheduled,State device)
consume settings regulation policy divider curve target report state = do
    -- The protocol fixture uses epoch zero and a known 12 MHz coordinate.
    -- This is explicit test correspondence, not clock discovery for real hardware.
    samples <- shown (ADC.observations (C.tick (fromIntegral (C.wireValue (ADC.nextClock report)))) report)
    let observation = NE.head samples
    (_,advanced) <- shown (R.advance (ADC.nominalStart observation) (pool state))
    temperature <- shown (Thermistor.convert divider curve (ADC.ratio observation))
    at <- maybe (Left "invalid sample time") Right (Thermal.sampleTime (fromIntegral (C.tickCount (ADC.nominalStart observation))/12000000))
    let sample = Thermal.Sample at temperature
    (output,next) <- case heater state of
        Nothing -> do
            seeded <- shown (Heater.begin settings regulation policy sample)
            changed <- shown (Heater.setTarget (Heater.Temperature target) seeded)
            pure (Nothing,changed)
        Just previous -> do
            changed <- if reports state == 2 then shown (Heater.setTarget Heater.Off previous) else Right previous
            shown (Heater.observe (Output.PermitUntil at) sample changed)
    pure (output,state {pool=advanced,heater=Just next,reports=reports state+1})
  where
    shown :: Show e => Either e a -> Either String a
    shown = either (Left . show) Right

thermal :: IO (Heater.Settings,Heater.Regulation,Output.OutputPolicy,Thermistor.Divider,Thermistor.Calibration,Thermal.Temperature)
thermal = do
    let at = Span (Source "reactive.cfg" 1) 1 1
        just :: Maybe a -> IO a
        just = maybe (fail "invalid fixture") pure
        validated :: Validate a -> IO a
        validated value = case runValidation value of Report _ result -> right result
    lower <- just (Thermal.temperature 0)
    upper <- just (Thermal.temperature 120)
    ambient <- just (Thermal.temperature 25)
    target <- just (Thermal.temperature 60)
    power <- just (Thermal.powerLimit 1)
    settings <- validated (Heater.settings at lower upper (seconds 1))
    relay <- validated (Control.relay at power 2)
    policy <- validated (Output.outputPolicy at (Output.PolicySpec power 0.1 3 0.301 0.05 Output.EmitInhibited))
    pullup <- just (Thermistor.resistance 4700)
    inline <- just (Thermistor.resistance 0)
    nominal <- just (Thermistor.resistance 100000)
    beta <- just (Thermistor.beta 3950)
    divider <- right (Thermistor.divider pullup inline)
    curve <- right (Thermistor.calibration ambient nominal beta)
    pure (settings,Heater.Relay relay,policy,divider,curve,target)

timerCompletion :: Connection.Session link device Metadata -> Port.Transport link ()
timerCompletion connection = do
    now <- Port.now
    let due = C.after (seconds 0.02) now
        handlers = Run.Handlers (\at _ -> pure (at >= due)) (\_ _ state -> pure state)
            (\ready -> if ready then Nothing else Just due) (Right :: Bool -> Either String Bool)
    publisher <- liftIO (right (Publish.begin Publish.Processed now Outbox.empty connection))
    result <- Run.reactive handlers (Run.Options (C.after (seconds 1) now) Replay.Contiguous) (const (pure ())) False publisher
    case result of
        Run.Completed () (True,settled) -> do
            next <- liftIO (maybe (fail "timer publisher did not release") pure (Publish.release settled))
            applicationFailure next
        _ -> liftIO (fail "timer-only application completion waited for unrelated IO or the runner deadline")

applicationFailure :: Connection.Session link device Metadata -> Port.Transport link ()
applicationFailure connection = do
    now <- Port.now
    body <- liftIO (right (W.payload (wordsOf [12])))
    let handlers = Run.Handlers
            (\_ _ -> Publish.enqueue body [] (Right []) >> pure (Left "fixture failure"))
            (\_ _ state -> pure state) (const Nothing) id
    publisher <- liftIO (right (Publish.begin Publish.Processed now Outbox.empty connection))
    outcome <- Run.reactive handlers (Run.Options (C.after (seconds 1) now) Replay.Contiguous)
        (const (pure ())) (Right False :: Either String Bool) publisher
    case outcome of
        Run.Stopped (Run.Protocol (Run.ApplicationFailed "fixture failure")) (Left "fixture failure",retained) ->
            liftIO (check "application failure retains its state and unissued work without publishing it"
                (Publish.inFlight retained == 0 && Outbox.pending (Publish.unissued retained) == [Right []]))
        _ -> liftIO (fail "application failure lost state or issued tentative work")
