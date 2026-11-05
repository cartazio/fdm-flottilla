{-# LANGUAGE RoleAnnotations #-}
-- Conditional ordered link/buffer planning. Author: Carter Schonwald
module Fleetholm.Runtime.Transmission
    ( Service, service, serviceDuration, BitRate, bitRate, uart8N1Service, uart8N1Bytes, Problem (..)
    , Ordering (..), Transfer, transfer, transferJob, transferService, transferDelay
    , State, start, availableAfter, nextSend, slotAvailability
    , Scheduled, scheduledTransfer, sentAt, earliestArrival, latestArrival
    , Failure (..), schedule, plan
    ) where

import Prelude hiding (Ordering)
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as B
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Runtime.Dispatch qualified as S
import Fleetholm.Runtime.Internal.SlotPool qualified as P
import Fleetholm.Mechanics
import Fleetholm.Backend.Klipper.Wire qualified as W
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty)
import Data.Semigroup (stimes)

-- A service is an opaque point latency. Keeping the validated representation
-- lets total latency compose without revalidation or fabricated failure cases.
newtype Service = Service S.Latency deriving (Eq, Show)
-- Store the exact per-bit period once.
newtype BitRate = BitRate Service deriving (Eq, Show)
data Problem = NegativeService | NonPositiveBitRate deriving (Eq, Show)

service :: Quantity Time Rational -> Either Problem Service
service t = first (const NegativeService) (Service <$> S.latency t t)
serviceDuration :: Service -> Quantity Time Rational
serviceDuration (Service delay) = S.minimumLatency delay

bitRate :: Rational -> Either Problem BitRate
bitRate r | r > 0 = first (const NonPositiveBitRate) (BitRate <$> service (seconds (1/r)))
          | otherwise = Left NonPositiveBitRate

-- Explicit UART 8N1 model, including frame header, CRC and sync. USB/CAN and
-- driver queues do not acquire this timing model merely by carrying these bytes.
uart8N1Service :: BitRate -> W.Frame -> Service
uart8N1Service rate = uart8N1Bytes rate . W.encodeFrame

-- Includes framing padding or a complete replay byte sequence. Empty service
-- is explicit; stimes itself need not accept zero multipliers.
uart8N1Bytes :: BitRate -> BS.ByteString -> Service
uart8N1Bytes (BitRate (Service perBit)) bytes
    | BS.null bytes = Service mempty
    | otherwise = Service (stimes (10*toInteger (BS.length bytes)) perBit)

data Ordering = SeparatedArrivals | FIFOChannel deriving (Eq, Show)

type role Transfer nominal representational
data Transfer device a = Transfer !Service !S.Latency !(D.Job device a) deriving (Eq, Show)

-- Service occupies the link deterministically; latency follows service and
-- encloses the remaining delay until device command processing. The caller
-- supplies both contracts. This constructor does not assert channel measurements.
transfer :: Service -> S.Latency -> D.Job device a -> Transfer device a
transfer = Transfer
transferJob :: Transfer device a -> D.Job device a
transferJob (Transfer _ _ j) = j
transferService :: Transfer device a -> Service
transferService (Transfer duration _ _) = duration
transferDelay :: Transfer device a -> S.Latency
transferDelay (Transfer _ delay _) = delay

type role State nominal
data State device = State !Ordering !S.Meaning !(B.Envelope device) !(C.Instant C.Host)
    !(Maybe (C.Instant C.Host,C.Instant C.Host)) !(P.Pool (C.Instant C.Host)) deriving (Eq, Show)

-- Clock assumptions are retained in the state so one plan cannot accidentally
-- change envelopes between reservations. Initial slot times are caller evidence.
start :: Ordering -> S.Meaning -> B.Envelope device -> C.Instant C.Host -> NonEmpty (C.Tick device) -> State device
start ordering meaning clocks available slots = State ordering meaning clocks available Nothing (P.pool (fmap release slots))
  where release = B.latestTime . B.timeAt clocks . C.tickPosition . fromInteger . C.tickCount

availableAfter :: C.Instant C.Host -> State device -> State device
availableAfter t (State o m c available previous slots) = State o m c (max t available) previous slots

nextSend :: State device -> C.Instant C.Host
nextSend (State _ _ _ available _ _) = available
slotAvailability :: State device -> [(C.Instant C.Host,Int)]
slotAvailability (State _ _ _ _ _ slots) = P.availability slots

type role Scheduled nominal representational
data Scheduled device a = Scheduled !(Transfer device a) !(C.Instant C.Host)
    !(C.Instant C.Host) !(C.Instant C.Host) deriving (Eq, Show)

scheduledTransfer :: Scheduled device a -> Transfer device a
scheduledTransfer (Scheduled t _ _ _) = t
sentAt, earliestArrival, latestArrival :: Scheduled device a -> C.Instant C.Host
sentAt (Scheduled _ t _ _) = t
earliestArrival (Scheduled _ _ t _) = t
latestArrival (Scheduled _ _ _ t) = t

newtype Failure = DispatchConflict S.Conflict deriving (Eq, Show)

schedule :: State device -> Transfer device a -> Either Failure (Scheduled device a,State device)
schedule (State ordering meaning clocks available previous slots) item@(Transfer duration delay j) = do
    -- Adding deterministic service preserves latency validity by construction.
    targetWindow <- first DispatchConflict (S.dispatch meaning clocks total (D.requested j))
    opportunity <- first DispatchConflict (S.notBefore lowerSend targetWindow)
    let send = S.earliest opportunity
        rawLower = C.after minimumDelay send
        upper = C.after maximumDelay send
        lower = case (ordering,previous) of
            (FIFOChannel,Just (precedingLower,_)) -> max precedingLower rawLower
            _ -> rawLower
        updated = case D.occupancy j of
            D.NoSlot -> slots
            D.SlotUntil release ->
                let retainedUntil = B.latestTime (B.timeAt clocks (C.tickPosition (fromInteger (C.tickCount release))))
                in P.replaceEarliest (max upper retainedUntil) slots
    pure (Scheduled item send lower upper,
        State ordering meaning clocks (C.after (serviceDuration duration) send) (Just (lower,upper)) updated)
  where
    minimumDelay = add (serviceDuration duration) (S.minimumLatency delay)
    maximumDelay = add (serviceDuration duration) (S.maximumLatency delay)
    total = case duration of Service pointDelay -> pointDelay <> delay
    subtractDelay d = C.after (scale (-1) d)
    orderedLower = case (ordering,previous) of
        (_,Nothing) -> available
        (SeparatedArrivals,Just (_,precedingUpper)) -> subtractDelay minimumDelay precedingUpper
        -- Ensure at least one FIFO-consistent realization. A tighter latest
        -- arrival can narrow a preceding uncertainty interval, not reverse order.
        (FIFOChannel,Just (precedingLower,_)) -> subtractDelay maximumDelay precedingLower
    resourceLower = case D.occupancy j of
        D.NoSlot -> available
        D.SlotUntil _ -> case (ordering,previous) of
            (FIFOChannel,Just (precedingLower,_)) | precedingLower >= P.nextAvailable slots -> available
            _ -> subtractDelay minimumDelay (P.nextAvailable slots)
    lowerSend = max available (max orderedLower resourceLower)

plan :: State device -> [Transfer device a] -> Either (Int,Failure) ([Scheduled device a],State device)
plan = go 0 []
  where
    go _ out state [] = Right (reverse out,state)
    go index out state (item:rest) = case schedule state item of
        Left failure -> Left (index,failure)
        Right (result,next) -> go (index+1) (result:out) next rest
