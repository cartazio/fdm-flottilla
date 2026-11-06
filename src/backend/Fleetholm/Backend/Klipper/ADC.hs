{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RoleAnnotations #-}
-- Provisional periodic ADC protocol; calibration and IO ownership are separate.
-- Author: Carter Schonwald
module Fleetholm.Backend.Klipper.ADC
    ( Format (..), Parameters, parameters, Input, input, number
    , Spec (..), Sampling, sampling, inputOf, sampleTicks, reportTicks, fullScale
    , encodeSetup, encodeStart, encodeDisable
    , Report, decode, nextClock, Observation, observations, nominalStart, rawSum, ratio
    , Problem (..)
    ) where

import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Ratio ((%))
import Data.Word (Word8, Word16, Word32)
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (Quantity, Time, inSeconds)

data Format = Legacy | Batched deriving (Eq,Show)
type role Parameters nominal
data Parameters device = Parameters !Format !Int32 !Int32 !Int32 !(C.Rate device) !Word32 deriving (Eq,Show)
type role Input nominal nominal
data Input sensor device = Input !Word8 !(Parameters device) deriving (Eq,Show)
input :: Word8 -> Parameters device -> Input sensor device
input = Input
number :: Input sensor device -> Word8
number (Input oid _) = oid

data Spec = Spec
    { samplePeriod :: !(Quantity Time Rational), sampleCount :: !Word8
    , reportPeriod :: !(Quantity Time Rational), samplesPerReport :: !Word8
    , sumBounds :: !(Word16,Word16), rangeCheckCount :: !Word8 } deriving (Eq,Show)
type role Sampling nominal nominal
data Sampling sensor device = Sampling !(Input sensor device) !Spec !Word32 !Word32 !Word32 deriving (Eq,Show)
inputOf :: Sampling sensor device -> Input sensor device
inputOf (Sampling target _ _ _ _) = target
sampleTicks, reportTicks, fullScale :: Sampling sensor device -> Word32
sampleTicks (Sampling _ _ ticks _ _) = ticks
reportTicks (Sampling _ _ _ ticks _) = ticks
fullScale (Sampling _ _ _ _ scale) = scale

data Problem = Dictionary !D.Problem | MissingScale | InvalidScale !Word32
    | InvalidSampleCount !Word8 | SumOverflow !Integer | InvalidBatchCount !Word8
    | InvalidSamplePeriod | InvalidReportPeriod | OverlappingPeriods | InvalidBounds !Word16 !Word16
    | Integer !W.IntegerProblem | WrongTag !Int32 | WrongObject !Word32
    | InvalidBuffer | TrailingBytes !Int | InvalidSum !Word32
    | ClockMismatch !Word32 !Word32 deriving (Eq,Show)

parameters :: D.Dictionary -> Format -> Either Problem (Parameters device)
parameters dictionary format = do
    setup <- first Dictionary (D.commandId "config_analog_in oid=%c pin=%u" dictionary)
    query <- first Dictionary (D.commandId (prefix <> batch <> suffix) dictionary)
    response <- first Dictionary (D.responseId (case format of
        Legacy -> "analog_in_state oid=%c next_clock=%u value=%hu"
        Batched -> "analog_in_state oid=%c next_clock=%u values=%*s") dictionary)
    rate <- first Dictionary (D.clockRate dictionary)
    scale <- first Dictionary (D.wordConstant "ADC_MAX" dictionary) >>= maybe (Left MissingScale) Right
    if scale == 0 || scale > 65535 then Left (InvalidScale scale)
        else Right (Parameters format setup query response rate scale)
  where
    prefix = "query_analog_in oid=%c clock=%u sample_ticks=%u sample_count=%c rest_ticks=%u"
    batch = case format of Legacy -> ""; Batched -> " bytes_per_report=%c"
    suffix = " min_value=%hu max_value=%hu range_check_count=%c"

-- Bounds are raw accumulated counts, not fractions. Covering the whole uint16
-- range can deliberately suppress range faults. rangeCheckCount=0 does NOT
-- disable checking: firmware faults on the first out-of-range sample.
-- Tick constraints below are necessary, not a hardware conversion-time proof.
sampling :: Input sensor device -> Spec -> Either (NonEmpty Problem) (Sampling sensor device)
sampling target@(Input _ (Parameters format _ _ _ rate scale)) spec = case faults of
    p:ps -> Left (p :| ps)
    [] -> Right (Sampling target spec (fromInteger sample) (fromInteger rest) (fromInteger total))
  where
    count = sampleCount spec
    total = toInteger scale * toInteger count
    batch = samplesPerReport spec
    sample = floor (inSeconds (samplePeriod spec) * C.ticksPerSecond rate)
    rest = floor (inSeconds (reportPeriod spec) * C.ticksPerSecond rate)
    (low,high) = sumBounds spec
    faults = [InvalidSampleCount count | count == 0]
        ++ [SumOverflow total | total > 65535]
        ++ [InvalidBatchCount batch | batch == 0 || batch > 24 || (format == Legacy && batch /= 1)]
        ++ [InvalidSamplePeriod | sample < 0 || sample >= 2147483648
            || inSeconds (samplePeriod spec) < 0 || (count > 1 && sample == 0)]
        ++ [InvalidReportPeriod | rest <= 0 || rest >= 2147483648]
        ++ [OverlappingPeriods | count > 1 && toInteger (count-1)*sample >= rest]
        ++ [InvalidBounds low high | low > high]

command :: Int32 -> [Word32] -> ByteString
command tag fields = W.encodeInt32 W.NativeBits tag <> B.concat (map (W.encodeWord32 W.NativeBits) fields)
encodeSetup :: Input sensor device -> Pin.Pin device -> ByteString
encodeSetup (Input oid (Parameters _ tag _ _ _ _)) pin = command tag [fromIntegral oid,Pin.number pin]
encodeStart :: Sampling sensor device -> C.WireTick device -> ByteString
encodeStart (Sampling (Input oid (Parameters format _ tag _ _ _)) spec sample rest _) at =
    command tag ([fromIntegral oid,C.wireValue at,sample,fromIntegral (sampleCount spec),rest]
        ++ (case format of Legacy -> []; Batched -> [2*fromIntegral (samplesPerReport spec)])
        ++ [fromIntegral low,fromIntegral high,fromIntegral (rangeCheckCount spec)])
  where (low,high) = sumBounds spec
encodeDisable :: Input sensor device -> ByteString
encodeDisable (Input oid (Parameters format _ tag _ _ _)) =
    command tag (fromIntegral oid : replicate (case format of Legacy -> 7; Batched -> 8) 0)

type role Report nominal nominal
data Report sensor device = Report !(C.WireTick device) !Word32 !Word32 !(NonEmpty Word16) deriving (Eq,Show)
nextClock :: Report sensor device -> C.WireTick device
nextClock (Report next _ _ _) = next

-- One complete response body, after transport framing. The IO owner must route
-- it to the active sampling configuration; the protocol has no generation ID.
decode :: Sampling sensor device -> ByteString -> Either Problem (Report sensor device)
decode plan@(Sampling (Input oid (Parameters format _ _ expected _ _)) spec _ rest scale) bytes = do
    (tag,b1) <- first Integer (W.decodeInt32 bytes)
    if tag /= expected then Left (WrongTag tag) else pure ()
    (object,b2) <- word b1
    if object /= fromIntegral oid then Left (WrongObject object) else pure ()
    (next,b3) <- word b2
    values <- case format of
        Legacy -> do
            (value,trailing) <- word b3
            if not (B.null trailing) then Left (TrailingBytes (B.length trailing)) else pure ()
            (:| []) <$> checked value
        Batched -> case B.uncons b3 of
            Nothing -> Left InvalidBuffer
            Just (len,body)
                | fromIntegral len /= B.length body || len /= 2*samplesPerReport spec -> Left InvalidBuffer
                | otherwise -> case pairs (B.unpack body) of
                    [] -> Left InvalidBuffer
                    v:vs -> traverse checked (v :| vs)
    pure (Report (C.wireTick next) rest (fullScale plan) values)
  where
    word = first Integer . W.decodeWord32
    checked value | value > scale = Left (InvalidSum value)
                  | otherwise = Right (fromIntegral value)
    pairs (lo:hi:remaining) = fromIntegral lo + 256*fromIntegral hi : pairs remaining
    pairs _ = []

type role Observation nominal nominal
data Observation sensor device = Observation !(C.Tick device) !Word16 !Word32 deriving (Eq,Show)
nominalStart :: Observation sensor device -> C.Tick device
nominalStart (Observation at _ _) = at
rawSum :: Observation sensor device -> Word16
rawSum (Observation _ value _) = value
ratio :: Observation sensor device -> Rational
ratio (Observation _ value scale) = toInteger value % toInteger scale

-- Resolve the report's clock epoch externally, retaining device identity. The
-- wire clock denotes the NEXT period. Back-projection assumes no sample loss;
-- firmware supplies neither per-sample timestamps nor a loss counter. These
-- are nominal period starts, not physical ADC conversion instants.
observations :: C.Tick device -> Report sensor device -> Either Problem (NonEmpty (Observation sensor device))
observations resolved (Report next rest scale values)
    | C.wireValue (C.lowWord resolved) /= C.wireValue next =
        Left (ClockMismatch (C.wireValue next) (C.wireValue (C.lowWord resolved)))
    | otherwise = Right (NE.zipWith observe (count :| [count-1,count-2..1]) values)
  where
    count = toInteger (NE.length values)
    observe behind value = Observation (C.tick (C.tickCount resolved-behind*toInteger rest)) value scale
