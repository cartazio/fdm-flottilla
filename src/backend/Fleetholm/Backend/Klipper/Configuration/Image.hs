{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional compiler for firmware object declarations.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Configuration.Image
    ( Stepper (..), DirectionSense (..), Build, stepper, stepperWith, compile
    , Uart (..), UartWiring (..), uart
    , Endstop (..), endstop
    , PWM (..), pwm
    , AnalogInput (..), analogInput
    , trigger
    , Binding, objectId, signal, bindingDirection, encode, Image, bindings, configurationIdentity, creation, restart
    ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word8, Word32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.ADC qualified as ADC
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.PWM qualified as P
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as S
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.TMCUART qualified as UART
import Fleetholm.Backend.Klipper.Trigger qualified as Trigger
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic
import Fleetholm.Duty qualified as Duty
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as Steps

data DirectionSense = Normal | Reversed deriving (Eq,Show)
-- Names refer to one firmware dictionary. Board aliases precede this boundary.
-- Pin polarity is source intent; the driver and dictionary select the wire mode.
data Stepper = Stepper
    { label :: !(Located Text), stepPin :: !(Located Text), directionPin :: !(Located Text)
    , stepPolarity :: !Signal.Polarity, directionSense :: !DirectionSense
    , pulseWidth :: !(Located (Quantity Time Rational))
    } deriving (Eq,Show)

data UartWiring = SingleWire !(Located Text) | TwoWire !(Located Text) !(Located Text) deriving (Eq,Show)
data Uart = Uart
    { uartLabel :: !(Located Text), uartWiring :: !UartWiring, uartPullUp :: !Bool
    , uartBitPeriod :: !(Located (Quantity Time Rational))
    } deriving (Eq,Show)

-- Pull-up is electrical configuration. Active-low interpretation and a
-- coordinate reference belong to the consumer of the observed pin level.
data Endstop = Endstop
    { endstopLabel :: !(Located Text), endstopPin :: !(Located Text), endstopPullUp :: !Bool
    } deriving (Eq,Show)

data PWM = PWM
    { pwmLabel :: !(Located Text), pwmPin :: !(Located Text), pwmMode :: !P.Mode
    , pwmPolarity :: !Pin.Polarity, pwmCycle :: !(Located (Quantity Time Rational))
    , pwmMaximumDuration :: !(Located (Quantity Time Rational)) } deriving (Eq,Show)

data AnalogInput = AnalogInput
    { analogLabel :: !(Located Text), analogPin :: !(Located Text)
    , analogFormat :: !ADC.Format } deriving (Eq,Show)

type role Binding nominal nominal
data Binding actuator device = Binding !(Command.ObjectId actuator device) !(Command.Tags device)
    !DirectionSense !(Signal.Selection device)
    deriving (Eq,Show)
objectId :: Binding actuator device -> Command.ObjectId actuator device
objectId (Binding oid _ _ _) = oid
signal :: Binding actuator device -> Signal.Selection device
signal (Binding _ _ _ selected) = selected
bindingDirection :: Binding actuator device -> DirectionSense
bindingDirection (Binding _ _ sense _) = sense

-- Direction polarity is applied at this boundary, not by changing geometry or
-- pretending config_stepper contains a direction-inversion field.
encode :: Binding actuator device -> Command.Command actuator device -> ByteString
encode (Binding oid tags sense _) command = Command.encode W.NativeBits tags oid $ case (sense,command) of
    (Reversed,Command.SetDirection Steps.Forward) -> Command.SetDirection Steps.Backward
    (Reversed,Command.SetDirection Steps.Backward) -> Command.SetDirection Steps.Forward
    _ -> command

type role Image nominal representational
data Image device a = Image a !Config.Identity ![W.Payload] ![W.Payload] deriving (Eq,Show)
bindings :: Image device a -> a
bindings (Image value _ _ _) = value
configurationIdentity :: Image device a -> Config.Identity
configurationIdentity (Image _ token _ _) = token
creation, restart :: Image device a -> [W.Payload]
creation (Image _ _ bodies _) = bodies
restart (Image _ _ _ bodies) = bodies

data Claim = Claim !Span !Text
data Inventory = Inventory !Integer !(Seq ByteString) !(Seq ByteString)
    !(Map Word32 [Claim]) !(Map Text [Span])
data Context = Context !D.Dictionary !S.PulseRounding

-- Outer state assigns identities in declaration order; inner validation
-- accumulates independent faults. No output escapes unless the whole image
-- succeeds. The applicative result may be a heterogeneous record of bindings.
type role Build nominal nominal
newtype Build device a = Build (Context -> State.State Inventory (Validate a))
instance Functor (Build device) where
    fmap f (Build action) = Build (fmap (fmap f) . action)
instance Applicative (Build device) where
    pure value = Build (const (pure (pure value)))
    Build functions <*> Build arguments = Build $ \context ->
        liftA2 (<*>) (functions context) (arguments context)

checked :: Show problem => Span -> Text -> Either problem a -> Validate a
checked at code = either (failure at code . T.pack . show) pure

inContext :: (Context -> Validate a) -> Build device a
inContext action = Build (pure . action)

-- Allocation, naming and pin ownership are common object operations. Their
-- state survives independent validation errors so later conflicts are visible.
reserve :: Located Text -> Build device Word8
reserve (Located at name) = Build $ \_ -> State.state $ \(Inventory next definitions resets claims names) ->
    let validName = if T.null (T.strip name) then failure at "empty-object" "object label must be nonempty" else pure ()
        number = if next < 255 then pure (fromInteger next)
            else failure at "object-capacity" "firmware allocation count is one byte; at most 255 object slots are available"
        names' = if T.null (T.strip name) then names else Map.insertWith (flip (++)) name [at] names
    in (number <* validName,Inventory (next+1) definitions resets claims names')

claimPin :: Located Text -> Text -> Located Text -> Build device (Pin.Pin device)
claimPin owner role (Located at name) = Build $ \(Context dictionary _) -> State.state $ \(Inventory next definitions resets claims names) ->
    let resolved = Pin.resolve dictionary name
        claims' = case resolved of
            Left _ -> claims
            Right pin -> Map.insertWith (flip (++)) (Pin.number pin)
                [Claim at (locatedValue owner <> "." <> role)] claims
    in (checked at "invalid-pin" resolved,Inventory next definitions resets claims' names)

-- Emit only after this declaration validates; final image validation still
-- owns publication. The result type can retain heterogeneous typed bindings.
define :: Build device (a,ByteString,[ByteString]) -> Build device a
define (Build action) = Build $ \context -> do
    prepared <- action context
    case runValidation prepared of
        Report _ (Left _) -> pure ()
        Report _ (Right (_,body,restarts)) -> State.modify' $ \(Inventory next definitions resets claims names) ->
            Inventory next (definitions |> body) (resets <> Seq.fromList restarts) claims names
    pure ((\(binding,_,_) -> binding) <$> prepared)

stepper :: Stepper -> Build device (Binding actuator device)
stepper = stepperWith Signal.SingleEdgeDriver

-- A switchable driver is an explicit embedding capability. Its implementation
-- must program the resulting binding's driver mode before enabling motion.
stepperWith :: Signal.Driver -> Stepper -> Build device (Binding actuator device)
stepperWith driver spec = define $ make
    <$> reserve (label spec)
    <*> inContext (\(Context dictionary _) -> checked at "stepper-schema" (S.resolve dictionary))
    <*> inContext (\(Context dictionary _) -> checked at "stepper-command-schema" (D.stepperTags dictionary))
    <*> claimPin (label spec) "step" (stepPin spec)
    <*> claimPin (label spec) "direction" (directionPin spec)
    <*> inContext (\(Context dictionary rounding) -> selectSignal dictionary rounding driver spec)
  where
    at = location (label spec)
    make raw tag tags step direction selected =
        let number = Command.objectId raw
        in (Binding number tags (directionSense spec) selected
            ,S.encode tag (S.Setup number step direction (Signal.edge selected) (Signal.pulse selected))
            ,[Command.encode W.NativeBits tags number (Command.ResetClock (Clock.wireTick 0))])

uart :: Uart -> Build device (UART.Bus device)
uart spec = define $ make
    <$> reserve (uartLabel spec)
    <*> inContext (\(Context dictionary _) -> checked at "uart-schema" (UART.resolveSetup dictionary))
    <*> pins
    <*> inContext (\(Context dictionary _) -> uartPeriod dictionary (uartBitPeriod spec))
    <* inContext (\(Context dictionary _) -> checked at "uart-command-schema" (UART.resolve dictionary))
  where
    at = location (uartLabel spec)
    pins = case uartWiring spec of
        SingleWire pin -> (\value -> (value,value)) <$> claimPin (uartLabel spec) "rx/tx" pin
        TwoWire rx tx -> (,) <$> claimPin (uartLabel spec) "rx" rx <*> claimPin (uartLabel spec) "tx" tx
    make raw tag (rx,tx) period =
        let target = UART.bus raw
        in (target,UART.encodeSetup tag (UART.Setup target rx (uartPullUp spec) tx period),[])

endstop :: Endstop -> Build device (E.Input sensor device)
endstop spec = define $ make
    <$> reserve (endstopLabel spec)
    <*> inContext (\(Context dictionary _) -> checked at "endstop-schema" (E.resolveSetup dictionary))
    <*> claimPin (endstopLabel spec) "input" (endstopPin spec)
  where
    at = location (endstopLabel spec)
    make raw tags pin =
        let target = E.input raw
        in (target,E.encodeSetup tags (E.Setup target pin (endstopPullUp spec)),[E.encodeDisable tags target])

-- Restart is a queued off update at a caller-supplied device clock. It cannot
-- use a zero-clock reset: startup must admit this update's time and move slot.
pwm :: PWM -> Clock.WireTick device -> Build device (P.Output actuator device)
pwm spec restartAt = define $ make
    <$> reserve (pwmLabel spec)
    <*> claimPin (pwmLabel spec) "output" (pwmPin spec)
    <*> inContext (\(Context dictionary _) -> pwmParameters dictionary spec)
  where
    make raw pin parameters =
        let target = P.output raw parameters
        in (target,B.concat (P.encodeSetup target pin),[P.encode target restartAt Duty.off])

-- Creation leaves sampling disabled. Attachment disables the old acquisition;
-- its owner must discard old reports and explicitly start the new schedule.
analogInput :: AnalogInput -> Build device (ADC.Input sensor device)
analogInput spec = define $ make
    <$> reserve (analogLabel spec)
    <*> claimPin (analogLabel spec) "analog input" (analogPin spec)
    <*> inContext (\(Context dictionary _) -> checked (location (analogLabel spec))
        "adc-schema" (ADC.parameters dictionary (analogFormat spec)))
  where
    make raw pin parameters = let target = ADC.input raw parameters
        in (target,ADC.encodeSetup target pin,[ADC.encodeDisable target])

pwmParameters :: D.Dictionary -> PWM -> Validate (P.Parameters device)
pwmParameters dictionary spec = case P.parameters dictionary (pwmMode spec) (pwmPolarity spec)
        (locatedValue (pwmCycle spec)) (locatedValue (pwmMaximumDuration spec)) of
    Left problem -> checked (case problem of
        P.InvalidCycle _ -> location (pwmCycle spec)
        P.InvalidMaximumDuration _ -> location (pwmMaximumDuration spec)
        _ -> location (pwmLabel spec)) "pwm-configuration" (Left problem)
    Right parameters -> case D.clockRate dictionary of
        Left problem -> checked (location (pwmLabel spec)) "clock-frequency" (Left problem)
        Right rate -> parameters <$ (rounded rate (pwmCycle spec) (P.cycleTicks parameters)
            *> rounded rate (pwmMaximumDuration spec) (P.maximumDurationTicks parameters))
  where
    rounded rate (Located at requested) ticks
        | fromIntegral ticks / Clock.ticksPerSecond rate == inSeconds requested = pure ()
        | otherwise = warning at "pwm-time-rounded" "PWM interval truncated to nominal device ticks"

-- Restart unregisters callbacks and leaves a silent trigger group. Like the
-- pinned host, it does not arm a timeout or attach any motors during setup.
trigger :: Located Text -> Build device (Trigger.Group event device)
trigger name = define $ make
    <$> reserve name
    <*> inContext (\(Context dictionary _) -> checked (location name) "trigger-schema" (Trigger.resolve dictionary))
  where
    make raw tags =
        let target = Trigger.group raw
        in (target,Trigger.encodeSetup tags target
            ,[Trigger.encode tags target (Trigger.Start (Clock.wireTick 0) 0 (Trigger.reason 0))])

uartPeriod :: D.Dictionary -> Located (Quantity Time Rational) -> Validate (UART.BitTime device)
uartPeriod dictionary (Located at duration) = case D.clockRate dictionary of
    Left problem -> checked at "clock-frequency" (Left problem)
    Right rate -> case UART.bitTime rate duration of
        Left problem -> checked at "uart-bit-period" (Left problem)
        Right period ->
            let represented = fromIntegral (UART.bitTicks period) / Clock.ticksPerSecond rate
                notice = if represented == inSeconds duration then pure () else warning at "uart-bit-period-rounded"
                    ("nominal UART bit period truncated from " <> T.pack (show (inSeconds duration))
                        <> " s to " <> T.pack (show represented) <> " s; baud-rate accuracy requires separate admission")
            in period <$ notice

selectSignal :: D.Dictionary -> S.PulseRounding -> Signal.Driver -> Stepper -> Validate (Signal.Selection device)
selectSignal dictionary rounding driver spec = case D.clockRate dictionary of
    Left problem -> checked at "clock-frequency" (Left problem)
    Right rate -> case Signal.select dictionary rounding driver (stepPolarity spec) duration of
        Left problem -> checked at "step-signal" (Left problem)
        Right selected ->
            let represented = fromIntegral (S.pulseTickCount (Signal.pulse selected)) / Clock.ticksPerSecond rate
                notice = case Signal.durationEncoding selected of
                    Signal.LegacyBothEdgesSentinel -> warning at "legacy-step-pulse"
                        "legacy both-edge mode encodes zero pulse ticks as a mode sentinel; this is not the requested duration"
                    Signal.TimedPulse | represented == inSeconds duration -> pure ()
                                      | otherwise -> warning at "pulse-rounded"
                        ("nominal pulse duration rounded from " <> T.pack (show (inSeconds duration))
                            <> " s to " <> T.pack (show represented) <> " s at the firmware's nominal clock rate")
                fallback = if driver == Signal.SwitchableDriver && Signal.driverMode selected == Signal.SingleEdgeMode
                    then warning at "step-edge-fallback" ("selected single-edge driver mode: " <> T.pack (show (Signal.reason selected)))
                    else pure ()
            in selected <$ (notice *> fallback)
  where Located at duration = pulseWidth spec

compile :: Span -> D.Dictionary -> S.PulseRounding -> Config.Identity -> Build device a -> Report (Image device a)
compile at dictionary rounding token (Build declarations) =
    let (value,inventory@(Inventory count definitions resets _ _)) = State.runState
            (declarations (Context dictionary rounding)) (Inventory 0 Seq.empty Seq.empty Map.empty Map.empty)
        validated = (,) <$> value <*> (checked at "configuration-schema" (Config.resolve dictionary)
            <* resources at dictionary inventory)
    in case runValidation validated of
        Report warnings (Left problems) -> Report warnings (Left problems)
        Report warnings (Right (result,tags)) ->
            let bodies = Config.encodeCommand tags (Config.AllocateOids (fromInteger count))
                    : toList definitions ++ [Config.encodeCommand tags (Config.FinalizeConfig token)]
                framed = Image result token <$> traverse frame bodies <*> traverse frame (toList resets)
                Report more outcome = runValidation framed
            in Report (warnings ++ more) outcome
  where frame = checked at "configuration-payload" . W.payload

resources :: Span -> D.Dictionary -> Inventory -> Validate ()
resources at dictionary (Inventory _ _ _ claims names) =
    conflicts *> duplicates *> reservations
  where
    conflicts = () <$ traverse collision (Map.toAscList claims)
    collision (pin,owners) | length owners < 2 = pure ()
                          | otherwise = () <$ traverse (\(Claim origin _) -> failure origin "pin-conflict"
                                ("firmware pin " <> T.pack (show pin) <> " claimed by " <> T.intercalate ", " [name | Claim _ name <- owners])) owners
    duplicates = () <$ traverse duplicate (Map.toAscList names)
    duplicate (name,origins) | length origins < 2 = pure ()
                             | otherwise = () <$ traverse (\origin -> failure origin "duplicate-object"
                                    ("object label declared multiple times: " <> name)) origins
    reservations = case D.reservations dictionary of
        Left problem -> checked at "firmware-reservations" (Left problem)
        Right entries -> case traverse resolve entries of
            Left problem -> checked at "firmware-reservations" (Left problem)
            Right known -> () <$ traverse reserved (catMaybes known)
    resolve (service,name) = case D.enumerationValue "pin" name dictionary of
        -- A reserved pad absent from the exported pin namespace cannot be
        -- selected by these declarations. Keep it out of the numeric claim map.
        Left (D.UnknownEnumerationValue _ _) -> Right Nothing
        Left problem -> Left problem
        Right number -> Right (Just (service,number))
    reserved (service,number) = () <$ traverse (\(Claim origin name) -> failure origin "reserved-pin"
        (name <> " uses firmware pin " <> T.pack (show number) <> " reserved for " <> service))
        (Map.findWithDefault [] number claims)
