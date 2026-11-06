{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module PWMAdmission (run, publication) where

import Control.Monad (forM_,unless)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import Data.List.NonEmpty qualified as NE
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.PWM qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Duty qualified as Duty
import Fleetholm.Host.Klipper.PWM qualified as PWM
import Fleetholm.Mechanics
import Fleetholm.Runtime.ClockBounds qualified as Bounds
import Fleetholm.Runtime.Dispatch qualified as Dispatch
import Fleetholm.Runtime.Reservation qualified as R
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Transmission qualified as Transmission
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Transport.Handle qualified as Port

data Device
data Heater
data Pool
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
check :: String -> Bool -> IO ()
check message ok = unless ok (fail message)
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

run :: IO ()
run = do
    dictionary <- B.readFile "test/fixtures/protocol/pwm-dictionary.json" >>= right . D.parse
    parameters <- right (Codec.parameters dictionary Codec.Hardware Pin.ActiveHigh (seconds 0.1) (seconds 3))
    let output = Codec.output 7 parameters :: Codec.Output Heater Device
    low <- right (C.rate 11998800)
    high <- right (C.rate 12001200)
    band <- right (Bounds.rateBand low high)
    observation <- right (Bounds.counterObservation (host 0) (host 0.001) (C.tick 1000000))
    delays <- right (Dispatch.latency (seconds 0.001) (seconds 0.004))
    empty <- right (R.start 1 (C.tick 0)) :: IO (R.State Pool Device)
    demand <- maybe (fail "duty fixture") pure (Duty.duty 0.5)
    nominalRate <- right (D.clockRate dictionary)
    let clocks = Bounds.begin band observation
        relation = C.clock (C.printTime (seconds 0)) (C.tickPosition 1000000) nominalRate
        at = C.truncateTick (C.toTicks relation (C.printTime (seconds 0.2)))
    (update,stream,reserved) <- right (PWM.admit clocks delays (host 0.01) at demand (PWM.begin output) empty)
    check "admission reserves exactly one shared move slot" (R.available reserved == 0)
    check "wire output uses the explicitly selected nominal print-time relation"
        (W.payloadBytes (PWM.payload update) == B.concat (map (W.encodeWord32 W.NativeBits) [54,7,3400000,128]))
    let window = PWM.window update
        first = Dispatch.earliest window
        lastInside = C.after (seconds (-0.000001)) (Dispatch.latest window)
        middle = C.after (scale (1/2) (C.elapsed lastInside first)) first
    check "the activation deadline is exclusive" (Dispatch.upperBoundary window == Dispatch.Exclusive
        && not (Dispatch.contains (Dispatch.latest window) window))
    -- Independent members of the assumed clock family and latency interval.
    forM_ [11998800,12000000,12001200] $ \rate -> forM_ [0,0.0005,0.001] $ \sampled ->
        forM_ [first,middle,lastInside] $ \sent -> forM_ [0.001,0.0025,0.004] $ \delay -> do
            let arrived = floor (1000000 + rate*(inSeconds (C.timeCoordinate sent)+delay-sampled)) :: Integer
            check "every checked arrival precedes activation and remains inside the signed timer horizon"
                (arrived < C.tickCount at && C.tickCount at-arrived < 2147483648)
    check "a late update is rejected, not silently shifted" $ case PWM.admit clocks delays (host 0.3) at demand (PWM.begin output) empty of
        Left _ -> True
        _ -> False
    check "one output's scheduled times strictly increase" $ case PWM.admit clocks delays (host 0.01) at demand stream empty of
        Left _ -> True
        _ -> False
    check "a non-default output cannot exceed the configured watchdog gap" $ case
        PWM.admit clocks delays (host 0.01) (C.tick 39400001) Duty.off stream empty of
            Left _ -> True
            _ -> False
    _ <- right (PWM.admit clocks delays (host 0.01) (C.tick 39400000) Duty.off stream empty)
    check "a full shared pool prevents another original publication" $ case
        PWM.admit clocks delays (host 0.01) (C.tick 3500000) demand stream reserved of
            Left _ -> True
            _ -> False
    (_,processed) <- right (R.processed (PWM.ticket update) reserved)
    (_,pastActivation) <- right (R.advance (C.tick 4000000) processed)
    check "clock passage does not fabricate execution of the PWM interrupt handler" (R.available pastActivation == 0)
    (_,released) <- right (R.released (PWM.ticket update) pastActivation)
    check "an explicit release witness retires the processed allocation" (R.available released == 1)
    -- Quantization to the configured default is the firmware's watchdog rule.
    tiny <- maybe (fail "tiny duty fixture") pure (Duty.duty 0.001)
    (_,inactive,_) <- right (PWM.admit clocks delays (host 0.01) at tiny (PWM.begin output) empty)
    _ <- right (PWM.admit clocks delays (host 0.01) (C.tick 39400001) demand inactive empty)
    check "independent ordering, deadline and capacity failures accumulate" $ case
        PWM.admit clocks delays (host 0.3) at demand stream reserved of
            Left problems -> length (NE.toList problems) == 3
            _ -> False
    invertedParameters <- right (Codec.parameters dictionary Codec.Hardware Pin.ActiveLow (seconds 0.1) (seconds 3))
    let inverted = Codec.output 8 invertedParameters :: Codec.Output Heater Device
    (_,invertedOff,_) <- right (PWM.admit clocks delays (host 0.01) at tiny (PWM.begin inverted) empty)
    _ <- right (PWM.admit clocks delays (host 0.01) (C.tick 39400001) demand invertedOff empty)
    (_,invertedOn,_) <- right (PWM.admit clocks delays (host 0.01) at demand (PWM.begin inverted) empty)
    check "active-low output uses the same logical watchdog rule" $ case
        PWM.admit clocks delays (host 0.01) (C.tick 39400001) Duty.off invertedOn empty of
            Left _ -> True
            _ -> False
    -- Full ticks retain ordering across the wire's modulo-2^32 boundary.
    wrappedObservation <- right (Bounds.counterObservation (host 0) (host 0.001) (C.tick 4294000000))
    (wrapped,_,_) <- right (PWM.admit (Bounds.begin band wrappedObservation) delays (host 0.01)
        (C.tick 4296400000) demand (PWM.begin output) empty)
    check "only encoding reduces the target modulo 2^32"
        (W.payloadBytes (PWM.payload wrapped) == B.concat (map (W.encodeWord32 W.NativeBits) [54,7,1432704,128]))
    limits <- right (Reliable.limits 2 128)
    sequence0 <- right (W.sequenceNumber 0)
    timing <- right (RoundTrip.config RoundTrip.MeasuredFirst (seconds 0.025) (seconds 5) (seconds 0.001))
    baud <- right (Transmission.bitRate 250000)
    let buffered = Link.startBuffered limits sequence0 baud timing (host 0.01) :: Link.Session () Device (R.Ticket Pool)
        (rejected,unchanged) = Link.run buffered
            (Link.send (host 0.01) (PWM.payload update) [PWM.window update] (PWM.ticket update))
    check "buffered transport cannot discard a PWM publication window"
        (rejected == Left Link.UnverifiedTiming && unchanged == buffered)
    putStrLn "PWM admission: robust send windows, ordered updates, wire-level watchdog, shared capacity and explicit release evidence passed"

-- Exercise the enqueue adapter on an identified connection from the real-pipe
-- fixture. Its buffered transport must retain the rejected original and ticket.
publication :: Eq metadata => Codec.Output actuator device -> R.State pool device
    -> (R.Ticket pool -> metadata) -> Connection.Session link device metadata -> Port.Transport link ()
publication output pool metadata connection = do
    now <- Port.now
    liftIO $ do
        rate <- right (C.rate 12000000)
        band <- right (Bounds.rateBand rate rate)
        observation <- right (Bounds.counterObservation now now (C.tick 30000000))
        delays <- right (Dispatch.latency (seconds 0.001) (seconds 0.004))
        (update,_,_) <- right (PWM.admit (Bounds.begin band observation) delays now
            (C.tick 32400000) Duty.off (PWM.begin output) pool)
        publisher <- right (Publish.begin Publish.Processed now Outbox.empty connection)
        let ((),queued) = Publish.run publisher (PWM.enqueue metadata update)
            (result,retained) = Publish.run queued (Publish.service now Replay.Contiguous)
        check "the publisher preserves a PWM deadline through its transport rejection"
            (result == Left (Publish.Transport (Connection.Transport Link.UnverifiedTiming)))
        check "failed publication retains the admitted ticket without issuing a frame"
            (Outbox.pending (Publish.unissued retained) == [metadata (PWM.ticket update)]
                && Publish.inFlight retained == 0)
