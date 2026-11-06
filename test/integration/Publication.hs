{-# LANGUAGE OverloadedStrings #-}
-- Compiled multi-channel motion through the established-link owner.
-- Author: Carter Schonwald
module Publication (run) where

import Control.Monad (foldM, forM_, unless)
import Data.ByteString qualified as B
import Data.List (transpose)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Word (Word8)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Runtime.ClockBounds qualified as ClockBounds
import Fleetholm.Runtime.Delivery qualified as Delivery
import Fleetholm.Runtime.Dispatch qualified as Dispatch
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Stream qualified as Stream
import Fleetholm.Runtime.Transmission qualified as Transmission
import Firmware qualified

data Motor
data Connection
type Command = Command.Command Motor Sim.Device
type Session = Link.Session Connection Sim.Device Int
data Lane = Lane Word8 [Command] [(Steps.Direction,C.Tick Sim.Device)]
data Peer = Peer Int Stream.State [(Word8,Command)]

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

compile :: Sim.Profile -> Host.Plan -> (Word8,Path.Channel) -> IO Lane
compile profile plan (oid,channel) = do
    output <- right (Host.channel (Sim.lowering profile) channel (Sim.grid profile) (Steps.stepIndex 0) plan)
    commands <- traverse (\case
        Host.Device command -> pure command
        Host.WaitUntil _ -> fail "preload fixture unexpectedly contains a source barrier") (Host.instructions output)
    let requested = [(Pulse.direction request,Pulse.atTick request) |
            Host.Run chunk <- Host.events output, request <- NE.toList (K.requests chunk)]
    pure (Lane oid commands requested)

-- The peer owns its expected wire sequence independently of the host ledger.
-- Only accepted frames reach the command decoder; duplicate resets/queues
-- would otherwise corrupt the reconstructed motion.
receive :: Command.Tags Sim.Device -> B.ByteString -> Peer -> IO Peer
receive tags bytes (Peer expected decoder accepted) = do
    let (events,next) = Stream.feed bytes decoder
    (frontier,commands) <- foldM step (expected,accepted) events
    pure (Peer frontier next commands)
  where
    step state@(frontier,commands) event = case event of
        Stream.Received _ frame
            | fromIntegral (W.sequenceValue (W.frameSequence frame)) == frontier `mod` 16 -> do
                let body = W.payloadBytes (W.framePayload frame)
                (_,afterTag) <- right (W.decodeInt32 body)
                (oid,_) <- right (W.decodeWord32 afterTag)
                check "peer object belongs to the compiled machine" (oid < 4)
                (command,rest) <- right (Command.decode tags (Command.objectId (fromIntegral oid)) body)
                check "one complete command per fixture frame" (B.null rest)
                pure (frontier+1,(fromIntegral oid,command):commands)
        _ -> pure state

-- Deliberately split inside the frame header to exercise the stream decoder.
deliver :: Command.Tags Sim.Device -> B.ByteString -> Peer -> IO Peer
deliver tags bytes peer = receive tags (B.take 1 bytes) peer >>= receive tags (B.drop 1 bytes)

emitted :: Either (Link.Problem Connection) (Link.Decision Connection) -> IO (Link.Output Connection)
emitted result = right result >>= \case
    Link.Emit output -> pure output
    other -> fail ("expected link output: " ++ show other)

complete :: Session -> Link.Output Connection -> IO Session
complete session output = do
    let (result,next) = Link.run session (Link.complete (Link.finishes output) (Link.identifier output) Link.Written)
    _ <- right result
    pure next

replay :: Command.Tags Sim.Device -> Session -> Peer -> IO (Session,Peer,C.Instant C.Host)
replay tags session peer = case Link.nextWake session of
    Just (Link.RetryWake at _) -> do
        let (result,writing) = Link.run session (Link.service at Replay.Contiguous)
        output <- emitted result
        nextPeer <- deliver tags (Link.bytes output) peer
        next <- complete writing output
        pure (next,nextPeer,Link.finishes output)
    other -> fail ("expected retry obligation: " ++ show other)

run :: IO ()
run = do
    profile <- right Sim.cartesian
    let Host.Report _ planned = Host.gcode (Sim.planner profile) Path.EndpointKnots "publication.gcode"
            "G1 X0.2 Y0.1 F60\nG1 X0 Y0\n"
    (plan,_) <- right planned
    -- Finish every channel before creating the transport session. The finite
    -- preload policy preserves each lane's order, interleaving lanes round-robin.
    lanes <- traverse (compile profile plan) [(0,Path.MotorA),(1,Path.MotorB),(2,Path.MotorZ),(3,Path.Extruder)]
    let commands = concat (transpose [[(oid,command) | command <- lane] | Lane oid lane _ <- lanes])
        queueCount = length [() | (_,Command.QueueSteps _) <- commands]
    check "fixture crosses a wire sequence wrap" (length commands > 16)
    check "finite preload fits its declared 64 move slots without assuming releases" (queueCount <= 64)
    lossIndex <- case [i | (i,(_,Command.QueueSteps _)) <- zip [0..] commands] of
        first:_ -> pure (first `div` 2 * 2)
        [] -> fail "fixture has no queued motion to replay"
    forM_ lanes $ \(Lane _ _ requests) ->
        check "all pulses follow the preload deadline" (all ((> C.tick 500000) . snd) requests)
    bodies <- traverse (\(oid,command) -> right (W.payload
        (Command.encode W.NativeBits (Sim.tags profile) (Command.objectId oid) command))) commands
    capacity <- right (Reliable.limits 2 128)
    sequence0 <- right (W.sequenceNumber 0)
    baud <- right (Transmission.bitRate 250000)
    config <- right (RoundTrip.config RoundTrip.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000)))
    rate <- right (C.rate 1000000)
    band <- right (ClockBounds.rateBand rate rate)
    observation <- right (ClockBounds.observation (host 0) (host 0) (C.tickPosition 0) (C.tickPosition 0))
    deadline <- right (Delivery.window (C.tick 0) (C.tick 500000))
    let clocks = ClockBounds.begin band observation
        initial = Link.start capacity sequence0 baud config (host 0) :: Session
        chunks [] = []
        chunks (x:xs) = (x :| take 1 xs) : chunks (drop 1 xs)
        prepare (index,body) = do
            -- Service includes frame overhead. The fixture assumes exact clocks
            -- and no extra processing delay; these are simulation assumptions.
            let service = Transmission.uart8N1Service baud (W.frame sequence0 body)
                duration = Transmission.serviceDuration service
            delay <- right (Dispatch.latency duration duration)
            window <- right (Dispatch.dispatch Dispatch.ContinuousCoordinate clocks delay deadline)
            pure (body,window,index)
        send (session,outbox,peer,now) index = do
            let ((result,remaining),writing) = Link.run session (Outbox.service now Replay.Contiguous outbox)
            output <- emitted result
            nextPeer <- if index == lossIndex then pure peer else deliver (Sim.tags profile) (Link.bytes output) peer
            next <- complete writing output
            pure (next,remaining,nextPeer,Link.finishes output)
        batch (session,outbox,peer,now,accepted) items = do
            (sent,remaining,seen,finished) <- foldM send (session,outbox,peer,now) items
            (ready,received,end) <- if NE.head items == lossIndex then do
                -- Lose a queued-motion frame, then lose the replay's ACK.
                -- A second replay reaches a peer that already accepted both.
                (retried,once,_) <- replay (Sim.tags profile) sent seen
                replay (Sim.tags profile) retried once
              else pure (sent,seen,finished)
            let Peer frontier _ _ = received
                at = C.after (seconds (1/1000)) end
            ackSequence <- right (W.sequenceNumber (fromIntegral (frontier `mod` 16)))
            empty <- right (W.payload B.empty)
            let ack = W.encodeFrame (W.frame ackSequence empty)
                (result,settled) = Link.run ready (Link.receive at ack)
            notices <- right result
            check "batch releases link credit and retry obligation"
                (null (Link.pending settled) && Link.nextWake settled == Nothing && Link.stopped settled == Nothing)
            pure (settled,remaining,received,at,accepted ++ [i | Link.Accepted _ i <- notices])
    prepared <- traverse prepare (zip [0..] bodies)
    let outbox = foldl' (\queue (body,window,index) -> Outbox.enqueue body [window] index queue) Outbox.empty prepared
    (_,remaining,Peer frontier _ reversed,end,accepted) <- foldM batch
        (initial,outbox,Peer 0 Stream.empty [],host 0,[]) (chunks [0..length bodies-1])
    let received = reverse reversed
    check "peer accepts compiled commands exactly once and in publication order"
        (frontier == length commands && received == commands && accepted == [0..length commands-1])
    check "all compiled frames have transferred out of the outbox" (Outbox.pending remaining == [])
    check "preload completes before the declared deadline" (end < host (1/2))
    forM_ lanes $ \(Lane oid _ expected) -> do
        actual <- Firmware.execute [command | (target,command) <- received, target == oid]
        check "runtime accepted motion reproduces each compiled pulse" (actual == expected)
    check "fixture exercises two moving and two stationary channels"
        ([length requests | Lane _ _ requests <- lanes] == [32,16,0,0])
    putStrLn ("publication integration: " ++ show (length commands)
        ++ " compiled commands through bounded link credit, sequence wrap, dropped frame/ACK and exact peer pulse reconstruction")
