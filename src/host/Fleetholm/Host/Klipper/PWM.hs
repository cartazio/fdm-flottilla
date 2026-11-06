{-# LANGUAGE RoleAnnotations #-}
-- Provisional admission of scheduled output updates. Author: Carter Schonwald
module Fleetholm.Host.Klipper.PWM
    ( Stream, begin, Update, payload, window, ticket, Problem (..), admit, enqueue ) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Backend.Klipper.PWM qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Duty (Duty,off)
import Fleetholm.Runtime.ClockBounds qualified as Bounds
import Fleetholm.Runtime.Delivery qualified as Delivery
import Fleetholm.Runtime.Dispatch qualified as Dispatch
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Reservation qualified as R

-- One lineage per configured output/MCU epoch, initially at its default value
-- with no queued updates. This remembers admitted intentions, not observations.
-- Keep the returned stream and pool together, including after publication failure.
type role Stream nominal nominal
data Stream actuator device = Stream !(Codec.Output actuator device) !(Maybe (C.Tick device,Duty))
    deriving (Eq,Show)

begin :: Codec.Output actuator device -> Stream actuator device
begin output = Stream output Nothing

type role Update nominal nominal nominal
data Update pool actuator device = Update !W.Payload !(Dispatch.Window device) !(R.Ticket pool)
    deriving (Eq,Show)

payload :: Update pool actuator device -> W.Payload
payload (Update body _ _) = body
window :: Update pool actuator device -> Dispatch.Window device
window (Update _ bounds _) = bounds
ticket :: Update pool actuator device -> R.Ticket pool
ticket (Update _ _ allocation) = allocation

data Problem pool device = Unordered !(C.Tick device) !(C.Tick device)
    | WatchdogGap !(C.Tick device) !(C.Tick device)
    | ArrivalWindow !Delivery.Problem | PublicationWindow !Dispatch.Conflict
    | Encoding !W.FrameProblem | Reservation !(R.Problem pool device)
    deriving (Eq,Show)

-- Conditional on the supplied CONSTANT-RATE clock family and end-to-end
-- initiation-to-command-processing latency bounds. Neither is measured here.
-- Arrival must precede activation, within the signed 32-bit timer horizon.
-- Independent order/watchdog/timing/encoding/capacity errors accumulate; failure
-- returns neither an advanced stream nor a pool. No timestamp is shifted.
admit :: Bounds.Envelope device -> Dispatch.Latency -> C.Instant C.Host
    -> C.Tick device -> Duty -> Stream actuator device -> R.State pool device
    -> Either (NonEmpty (Problem pool device))
        (Update pool actuator device,Stream actuator device,R.State pool device)
admit clocks delays now at demand (Stream output previous) pool =
    case ordering ++ errors timing ++ errors body ++ errors allocation of
        p:ps -> Left (p :| ps)
        [] -> do
            bounds <- first (:| []) timing
            bytes <- first (:| []) body
            (reserved,next) <- first (:| []) allocation
            pure (Update bytes bounds reserved,Stream output (Just (at,demand)),next)
  where
    ordering = case previous of
        Nothing -> []
        Just (before,value) ->
            [Unordered before at | at <= before] ++
            [WatchdogGap before at | Codec.dutyValue output value /= Codec.dutyValue output off
                , duration > 0, C.tickCount at-C.tickCount before > duration]
    duration = toInteger (Codec.maximumDurationTicks (Codec.parametersOf output))
    timing = do
        arrival <- first ArrivalWindow (Delivery.window
            (C.tick (C.tickCount at-2147483647)) (C.tick (C.tickCount at-1)))
        first PublicationWindow (Dispatch.dispatch Dispatch.FloorCounter clocks delays arrival
            >>= Dispatch.notBefore now)
    body = first Encoding (W.payload (Codec.encode output (C.lowWord at) demand))
    -- Timer passage alone does not prove that the ISR has run move_free.
    allocation = first Reservation (R.reserve R.ByObservation pool)
    errors = either pure (const [])

-- Publish each admitted original once; retransmission belongs to the link.
-- Retain the ticket in metadata for command-processing reconciliation. A
-- transport without deadline support must reject this window, never erase it.
enqueue :: (R.Ticket pool -> metadata) -> Update pool actuator device
    -> Publish.Control link device metadata ()
enqueue metadata update = Publish.enqueue (payload update) [window update] (metadata (ticket update))
