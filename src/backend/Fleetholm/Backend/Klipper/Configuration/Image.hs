{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional compiler for firmware object declarations; currently steppers.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Configuration.Image
    ( Stepper (..), DirectionSense (..), Build, stepper, compile
    , Binding, objectId, encode, Image, bindings, configurationIdentity, creation, restart
    ) where

import Control.Monad.Trans.State.Strict qualified as State
import Data.ByteString (ByteString)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes)
import Data.Sequence (Seq, (|>))
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as Steps

data DirectionSense = Normal | Reversed deriving (Eq,Show)
-- Names refer to one firmware dictionary. Board aliases and driver capability
-- selection precede this boundary; Edge is an explicitly selected wire mode.
data Stepper = Stepper
    { label :: !(Located Text), stepPin :: !(Located Text), directionPin :: !(Located Text)
    , stepEdge :: !S.Edge, directionSense :: !DirectionSense
    , pulseWidth :: !(Located (Quantity Time Rational))
    } deriving (Eq,Show)

type role Binding nominal nominal
data Binding actuator device = Binding !(Command.ObjectId actuator device) !(Command.Tags device) !DirectionSense
    deriving (Eq,Show)
objectId :: Binding actuator device -> Command.ObjectId actuator device
objectId (Binding oid _ _) = oid

-- Direction polarity is applied at this boundary, not by changing geometry or
-- pretending config_stepper contains a direction-inversion field.
encode :: Binding actuator device -> Command.Command actuator device -> ByteString
encode (Binding oid tags sense) command = Command.encode W.NativeBits tags oid $ case (sense,command) of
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

stepper :: Stepper -> Build device (Binding actuator device)
stepper spec = Build $ \(Context dictionary rounding) -> State.state $ \(Inventory next definitions resets claims names) ->
    let at = location (label spec)
        name = locatedValue (label spec)
        pin field = runValidation (checked (location field) "invalid-pin" (S.pin dictionary (locatedValue field)))
        step = pin (stepPin spec)
        direction = pin (directionPin spec)
        oid = if next < 255 then pure (Command.objectId (fromInteger next))
            else failure at "object-capacity" "firmware allocation count is one byte; at most 255 object slots are available"
        named = if T.null (T.strip name) then failure at "empty-actuator" "actuator label must be nonempty" else pure ()
        values = (,,,,,) <$> oid
            <*> checked at "stepper-schema" (S.resolve dictionary)
            <*> checked at "stepper-command-schema" (D.stepperTags dictionary)
            <*> fromReport step <*> fromReport direction <*> pulse dictionary rounding (pulseWidth spec)
            <* named
        prepared = make <$> values
        make (number,tag,tags,step',direction',width) =
            (Binding number tags (directionSense spec)
            ,S.encode tag (S.Setup number step' direction' (stepEdge spec) width)
            ,Command.encode W.NativeBits tags number (Command.ResetClock (Clock.wireTick 0)))
        (definitions',resets') = case runValidation prepared of
            Report _ (Right (_,body,reset)) -> (definitions |> body,resets |> reset)
            _ -> (definitions,resets)
        claim role field report rest = case report of
            Report _ (Right value) -> Map.insertWith (flip (++)) (S.pinNumber value)
                [Claim (location field) (name <> "." <> role)] rest
            _ -> rest
        claims' = claim "direction" (directionPin spec) direction (claim "step" (stepPin spec) step claims)
        names' = if T.null (T.strip name) then names else Map.insertWith (flip (++)) name [at] names
    in ((\(binding,_,_) -> binding) <$> prepared,Inventory (next+1) definitions' resets' claims' names')

pulse :: D.Dictionary -> S.PulseRounding -> Located (Quantity Time Rational) -> Validate (S.PulseTicks device)
pulse dictionary rounding (Located at duration) = case D.clockRate dictionary of
    Left problem -> checked at "clock-frequency" (Left problem)
    Right rate -> case S.quantizePulse rounding rate duration of
        Left problem -> checked at "pulse-width" (Left problem)
        Right width ->
            let represented = fromIntegral (S.pulseTickCount width) / Clock.ticksPerSecond rate
                notice = if represented == inSeconds duration then pure () else warning at "pulse-rounded"
                    ("nominal pulse duration rounded from " <> T.pack (show (inSeconds duration))
                        <> " s to " <> T.pack (show represented) <> " s at the firmware's nominal clock rate")
            in width <$ notice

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
                             | otherwise = () <$ traverse (\origin -> failure origin "duplicate-actuator"
                                    ("actuator label declared multiple times: " <> name)) origins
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
