{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Endstop object setup and sampling commands; no homing policy.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.Endstop
    ( Input, input, number, SetupTags, resolveSetup, Setup (..), encodeSetup, encodeDisable
    , Sampling, sampling, restTicks, confirmationTicks, SamplingProblem (..), encodeArm ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.Word (Word8,Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.Trigger qualified as Trigger
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C

type role Input nominal nominal
newtype Input sensor device = Input Word8 deriving (Eq,Show)
-- Identifies an existing object; construction alone does not configure its pin.
input :: Word8 -> Input sensor device
input = Input
number :: Input sensor device -> Word8
number (Input oid) = oid

type role SetupTags nominal
data SetupTags device = SetupTags !Int32 !Int32 deriving (Eq,Show)
data Setup sensor device = Setup !(Input sensor device) !(Pin.Pin device) !Bool deriving (Eq,Show)

resolveSetup :: D.Dictionary -> Either D.Problem (SetupTags device)
resolveSetup dictionary = SetupTags
    <$> D.commandId "config_endstop oid=%c pin=%c pull_up=%c" dictionary
    <*> D.commandId ("endstop_home oid=%c clock=%u sample_ticks=%u sample_count=%c"
        <> " rest_ticks=%u pin_value=%c trsync_oid=%c trigger_reason=%c") dictionary

encodeSetup :: SetupTags device -> Setup sensor device -> ByteString
encodeSetup (SetupTags tag _) (Setup target pin pullUp) = B.concat
    (W.encodeInt32 W.NativeBits tag : map (W.encodeWord32 W.NativeBits)
        [fromIntegral (number target),Pin.number pin,if pullUp then 1 else 0])

-- sample_count=0 takes the disable branch before trigger-object lookup. Zero
-- in the remaining fields is protocol padding, not a timer or trigger identity.
encodeDisable :: SetupTags device -> Input sensor device -> ByteString
encodeDisable (SetupTags _ tag) target = B.concat
    (W.encodeInt32 W.NativeBits tag : map (W.encodeWord32 W.NativeBits)
        [fromIntegral (number target),0,0,0,0,0,0,0])

type role Sampling nominal
data Sampling device = Sampling !Word32 !Word8 !Word32 !Bool deriving (Eq,Show)

restTicks :: Sampling device -> Word32
restTicks (Sampling _ _ rest _) = rest
-- Scheduled interval from the first qualifying sample to the last. Widen
-- before multiplication; this is not a bound on actual interrupt latency.
confirmationTicks :: Sampling device -> Integer
confirmationTicks (Sampling period count _ _) = toInteger period * (toInteger count-1)
data SamplingProblem = ZeroSamplePeriod | ZeroSamples | ZeroRestPeriod deriving (Eq,Show)
-- Raw periods are counts of this device's timer ticks, not seconds. This
-- constructor prevents disable/zero-period loops; rate calibration, timer
-- horizon and scheduling feasibility are the host operation's obligations.
sampling :: Word32 -> Word8 -> Word32 -> Bool -> Either SamplingProblem (Sampling device)
sampling sampleTicks count rest high
    | count == 0 = Left ZeroSamples
    | sampleTicks == 0 && count > 1 = Left ZeroSamplePeriod
    | rest == 0 = Left ZeroRestPeriod
    | otherwise = Right (Sampling sampleTicks count rest high)

-- Configure/start the trigger group and attach its motor callbacks before
-- arming this timer. The group must remain alive through sampling cleanup.
encodeArm :: SetupTags device -> Input sensor device -> C.WireTick device -> Sampling device
    -> Trigger.Group event device -> Trigger.Reason -> ByteString
encodeArm (SetupTags _ tag) target at (Sampling sampleTicks count rest high) group why = B.concat
    (W.encodeInt32 W.NativeBits tag : map (W.encodeWord32 W.NativeBits)
        [fromIntegral (number target),C.wireValue at,sampleTicks,fromIntegral count,rest
        ,if high then 1 else 0,fromIntegral (Trigger.number group),fromIntegral (Trigger.reasonCode why)])
