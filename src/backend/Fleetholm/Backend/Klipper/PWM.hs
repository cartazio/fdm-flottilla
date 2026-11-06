{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional PWM setup and output language for the pinned MCU protocol.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.PWM
    ( Mode (..), Parameters, parameters, Problem (..), cycleTicks, maximumDurationTicks
    , Output, output, number, parametersOf, encodeSetup, encode, dutyValue ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Duty (Duty, dutyFraction)
import Fleetholm.Mechanics (Quantity, Time, inSeconds)

data Mode = Software | Hardware deriving (Eq,Show)
data Tags = Soft !Int32 !Int32 !Int32 | Hard !Int32 !Int32 deriving (Eq,Show)
type role Parameters nominal
data Parameters device = Parameters !Tags !Pin.Polarity !Word32 !Word32 !Word32 deriving (Eq,Show)
data Problem = Dictionary !D.Problem | InvalidCycle !(Quantity Time Rational)
    | InvalidMaximumDuration !(Quantity Time Rational)
    | MissingHardwareScale | InvalidHardwareScale !Word32 deriving (Eq,Show)

-- Nominal tick conversion follows Klipper's truncation convention. It does
-- not certify the period selected by a chip's PWM prescaler or its oscillator.
-- A nonzero watchdog must remain nonzero after conversion; zero disables it.
parameters :: D.Dictionary -> Mode -> Pin.Polarity -> Quantity Time Rational -> Quantity Time Rational
    -> Either Problem (Parameters device)
parameters dictionary mode polarity period maximumDuration = do
    rate <- first Dictionary (D.clockRate dictionary)
    let cycleCount = floor (inSeconds period * C.ticksPerSecond rate) :: Integer
        durationCount = floor (inSeconds maximumDuration * C.ticksPerSecond rate) :: Integer
        cycleLimit = if mode == Software then 2147483647 else 4294967295
    if inSeconds period <= 0 || cycleCount < 1 || cycleCount > cycleLimit
        then Left (InvalidCycle period) else pure ()
    if inSeconds maximumDuration < 0 || durationCount > 2147483647
        || (inSeconds maximumDuration > 0 && durationCount == 0)
        then Left (InvalidMaximumDuration maximumDuration) else pure ()
    (tags,scale) <- case mode of
        Software -> (,fromInteger cycleCount) <$> (Soft
            <$> resolveCommand "config_digital_out oid=%c pin=%u value=%c default_value=%c max_duration=%u"
            <*> resolveCommand "set_digital_out_pwm_cycle oid=%c cycle_ticks=%u"
            <*> resolveCommand "queue_digital_out oid=%c clock=%u on_ticks=%u")
        Hardware -> do
            tags <- Hard
                <$> resolveCommand "config_pwm_out oid=%c pin=%u cycle_ticks=%u value=%hu default_value=%hu max_duration=%u"
                <*> resolveCommand "queue_pwm_out oid=%c clock=%u value=%hu"
            value <- first Dictionary (D.wordConstant "PWM_MAX" dictionary) >>= maybe (Left MissingHardwareScale) Right
            if value == 0 || value > 65535 then Left (InvalidHardwareScale value) else pure (tags,value)
    pure (Parameters tags polarity (fromInteger cycleCount) (fromInteger durationCount) scale)
  where
    resolveCommand name = first Dictionary (D.commandId name dictionary)

cycleTicks, maximumDurationTicks :: Parameters device -> Word32
cycleTicks (Parameters _ _ ticks _ _) = ticks
maximumDurationTicks (Parameters _ _ _ ticks _) = ticks

type role Output nominal nominal
data Output actuator device = Output !Word8 !(Parameters device) deriving (Eq,Show)
-- Low-level identity construction is not evidence that an object is configured.
output :: Word8 -> Parameters device -> Output actuator device
output = Output
number :: Output actuator device -> Word8
number (Output oid _) = oid
parametersOf :: Output actuator device -> Parameters device
parametersOf (Output _ settings) = settings

-- This profile starts and shuts down at logical off. Other startup/default
-- policies would require an explicit extension of the configuration contract.
encodeSetup :: Output actuator device -> Pin.Pin device -> [ByteString]
encodeSetup (Output oid (Parameters tags polarity cycleCount duration scale)) pin = case tags of
    Soft setup cycleTag _ ->
        [command setup [object,Pin.number pin,inactive,inactive,duration]
        ,command cycleTag [object,cycleCount]]
    Hard setup _ -> [command setup [object,Pin.number pin,cycleCount,inactive*scale,inactive*scale,duration]]
  where
    object = fromIntegral oid
    inactive = if polarity == Pin.ActiveLow then 1 else 0

-- Match the host's round-half-up conversion after polarity inversion. These
-- integer counts describe on-time/register demand, not measured power.
dutyValue :: Output actuator device -> Duty -> Word32
dutyValue (Output _ (Parameters _ polarity _ _ scale)) demand = floor (value * fromIntegral scale + 0.5)
  where value = if polarity == Pin.ActiveLow then 1-dutyFraction demand else dutyFraction demand

-- Each queued update occupies one MCU move slot until its timer handler frees it. This codec
-- does not admit shared queue capacity, clock horizons, or delivery deadlines.
encode :: Output actuator device -> C.WireTick device -> Duty -> ByteString
encode target@(Output oid (Parameters tags _ _ _ _)) at demand =
    command (case tags of Soft _ _ queue -> queue; Hard _ queue -> queue)
        [fromIntegral oid,C.wireValue at,dutyValue target demand]

command :: Int32 -> [Word32] -> ByteString
command tag values = B.concat (W.encodeInt32 W.NativeBits tag : map (W.encodeWord32 W.NativeBits) values)
