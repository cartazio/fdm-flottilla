{-# LANGUAGE OverloadedStrings #-}
-- Periodic acquisition over a real subprocess pipe; a protocol peer, not a plant.
-- Author: Carter Schonwald
module Acquisition (run, peerMain) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Concurrent (threadDelay)
import Control.Monad (foldM, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.IORef
import Data.List (partition, sortOn)
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.ADC qualified as ADC
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Identify qualified as Identify
import Fleetholm.Backend.Klipper.Query qualified as QueryCodec
import Fleetholm.Backend.Klipper.PWM qualified as PWM
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.ADC qualified as A
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Stream qualified as Stream
import Fleetholm.Runtime.Transmission qualified as Transmission
import Fleetholm.Runtime.Transport.Handle qualified as Port
import System.IO
import ReactivePublication qualified as Reactive

data Sensor
data Device
data Bed
data Motor
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
wordsOf :: [Word32] -> B.ByteString
wordsOf = B.concat . map (W.encodeWord32 W.NativeBits)

setup :: Bool -> Port.Transport link
    ((ADC.Input Sensor Device,Maybe (PWM.Output Bed Device,Image.Binding Motor Device)),Connection.Session link Device Reactive.Metadata)
setup shared = do
    now <- Port.now
    capacity <- liftIO (right (Reliable.limits 1 63))
    seed <- liftIO (right (W.sequenceNumber 7))
    rate <- liftIO (right (Transmission.bitRate 250000))
    timing <- liftIO (right (RoundTrip.config RoundTrip.MeasuredFirst (seconds 0.025) (seconds 1) (seconds 0.001)))
    connection <- liftIO (right (Connection.discoverBuffered capacity seed rate timing now (C.after (seconds 5) now)))
    identified <- Run.identify (Run.Options (C.after (seconds 5) now) Replay.Contiguous) (const (pure ())) connection
    (dictionary,settled) <- case identified of
        Run.Completed dictionary settled -> pure (dictionary,settled)
        Run.Stopped problem _ -> liftIO (fail (show problem))
    let origin = Span (Source "acquisition.cfg" 1) 1 1
        declaration = Image.AnalogInput (Located origin "sensor") (Located origin "PA1") ADC.Batched
        pwm = Image.PWM (Located origin "heater") (Located origin "PA2") PWM.Hardware Pin.ActiveHigh
            (Located origin (seconds 0.1)) (Located origin (seconds 3))
        motor = Image.Stepper (Located origin "motor") (Located origin "PA3") (Located origin "PA4")
            Pin.ActiveHigh Image.Normal (Located origin (seconds 0.000002))
        build = (,) <$> Image.analogInput declaration <*> (if shared
            then Just <$> ((,) <$> Image.pwm pwm (C.wireTick 12000000) <*> Image.stepper motor) else pure Nothing)
        Report _ compiled = Image.compile origin dictionary Stepper.RoundUpNominal (Config.identity 19) build
    image <- liftIO (right compiled)
    at <- Port.now
    owner <- liftIO (right (Configure.begin (Configure.fromImage 0 image) Configure.RequireUnconfigured at (C.after (seconds 5) at) settled))
    configured <- Run.configure (Run.Options (C.after (seconds 5) at) Replay.Contiguous) (const (pure ())) owner
    ready <- case configured of
        Run.Completed _ finished -> liftIO (maybe (fail "configuration did not release") pure (Configure.release finished))
        Run.Stopped problem _ -> liftIO (fail (show problem))
    pure (Image.bindings image,ready)

run :: String -> Port.Transport link ()
run mode = do
    ((input,outputs),ready) <- setup (mode == "adc-reactive")
    case outputs of
        Just (output,motor) -> Reactive.run input output motor ready
        Nothing -> acquire mode input ready

acquire :: String -> ADC.Input Sensor Device -> Connection.Session link Device Reactive.Metadata -> Port.Transport link ()
acquire mode input ready = do
    plan <- liftIO (right (ADC.sampling input (ADC.Spec (seconds 0.001) 8 (seconds 0.3) 1 (0,32760) 4)))
    checkedAt <- Port.now
    liftIO (boundaries plan ready (Right []) (C.after (seconds 1) checkedAt))
    acquisition <- liftIO (right (A.begin plan (C.wireTick 12000000) (Right []) ready))
    count <- liftIO (newIORef (0 :: Int))
    unrelated <- liftIO (newIORef (0 :: Int))
    started <- Port.now
    let onNotice (Connection.Unparsed body) | body == wordsOf [70,123] = liftIO (modifyIORef' unrelated (+1))
        onNotice _ = pure ()
        onReport report = do
            n <- liftIO (atomicModifyIORef' count (\n -> (n+1,n+1)))
            liftIO (check "periodic reports retain their device clocks"
                (C.wireValue (ADC.nextClock report) == 12000000 + fromIntegral n*3600000))
            pure (if n == 3 then A.StopSampling else A.Continue)
        limit = if mode == "adc-timeout" then 0.15 else 3
    outcome <- Run.acquire (Run.Options (C.after (seconds limit) started) Replay.Contiguous) onNotice onReport acquisition
    case (mode,outcome) of
        ("adc-timeout",Run.Stopped (Run.Expired _) retained) -> do
            liftIO $ do
                check "timeout does not claim acquisition stopped" (A.result retained == Nothing && A.release retained == Nothing)
                check "timeout retains the established transport" (Connection.dictionary (A.connectionState retained) /= Nothing)
            cleanupAt <- Port.now
            let stopping = snd (A.run retained A.requestStop)
            cleanup <- Run.acquire (Run.Options (C.after (seconds 1) cleanupAt) Replay.Contiguous) onNotice onReport stopping
            case cleanup of
                Run.Completed () finished -> liftIO (check "an expired scope can resume its retained owner for orderly stop"
                    (A.result finished == Just ()))
                Run.Stopped problem _ -> liftIO (fail (show problem))
        ("adc-malformed",Run.Stopped (Run.Protocol (A.Malformed _)) retained) -> liftIO $
            check "malformed acquisition remains unfinished" (A.result retained == Nothing)
        ("adc",Run.Completed () finished) -> do
            next <- liftIO $ do
                received <- readIORef count
                foreignReports <- readIORef unrelated
                check "continuous acquisition delivers three reports without retaining a growing history" (received == 3)
                check "other response owners keep their input" (foreignReports == 1)
                released <- maybe (fail "acquisition did not release") pure (A.release finished)
                check "only the ordered disable barrier releases the connection"
                    (Connection.inFlight released == 0 && not (Connection.writePending released))
                pure released
            after <- Port.now
            query <- liftIO (right (Query.begin QueryCodec.Uptime (Right []) after (C.after (seconds 1) after) next))
            resumed <- Run.query (Run.Options (C.after (seconds 1) after) Replay.Contiguous) (const (pure ())) query
            case resumed of
                Run.Completed sample _ -> liftIO (check "the released connection receives a fresh reply, not a stale stop barrier"
                    (C.tickCount (Query.reading sample) == 30000001))
                Run.Stopped problem _ -> liftIO (fail (show problem))
        _ -> liftIO (fail ("unexpected acquisition outcome: " ++ show outcome))
    liftIO (putStrLn ("acquisition pipe: " ++ mode ++ " passed"))

boundaries :: ADC.Sampling Sensor Device -> Connection.Session link Device a -> a -> C.Instant C.Host -> IO ()
boundaries plan connection metadata now = do
    owner <- right (A.begin plan (C.wireTick 12000000) metadata connection)
    let cancelled = snd (A.run owner A.requestStop)
    check "cancellation before issue has no command obligation" (A.result cancelled == Just ())
    let (issued,writing) = A.run owner (A.service now Replay.Contiguous)
    output <- emitted issued
    (startFrame,_) <- right (W.decodeFrame (Link.bytes output))
    let sequence1 = W.nextSequence (W.frameSequence startFrame)
        stopRequested = snd (A.run writing A.requestStop)
        at = C.after (seconds 0.01) now
        (completed,submitted) = A.run stopRequested (A.complete at (Link.identifier output) Link.Submitted)
    right completed
    acknowledged <- incoming sequence1 B.empty at submitted
    let later = C.after (seconds 0.1) now
        (stopping,stopWriting) = A.run acknowledged (A.service later Replay.Contiguous)
    disable <- emitted stopping
    (stopFrame,_) <- right (W.decodeFrame (Link.bytes disable))
    check "disable precedes uptime in the same ordered payload"
        (W.payloadBytes (W.framePayload stopFrame) == wordsOf [62,0,0,0,0,0,0,0,0,0,12])
    let sequence2 = W.nextSequence (W.frameSequence stopFrame)
        receivedAt = C.after (seconds 0.11) now
    receiptOnly <- incoming sequence2 (wordsOf [71]) receivedAt stopWriting
    check "disable receipt is not disable execution" (A.result receiptOnly == Nothing)
    answered <- incoming sequence2 (wordsOf [13,0,30000000]) receivedAt receiptOnly
    check "a barrier response cannot discard an outstanding write callback" (A.result answered == Nothing)
    let (settled,finished) = A.run answered (A.complete receivedAt (Link.identifier disable) Link.Submitted)
    right settled
    check "barrier response and write settlement release together" (A.result finished == Just ())
  where
    emitted result = right result >>= \case Link.Emit output -> pure output; other -> fail (show other)
    incoming sequence0 body at state = do
        payload <- right (W.payload body)
        let (received,next) = A.run state (A.receive at (W.encodeFrame (W.frame sequence0 payload)))
        _ <- right received
        pure next

-- This fixture independently recognizes the wire commands. Three periodic
-- reports come from its input loop, not from host callbacks. No physical clock
-- correspondence or thermal dynamics is asserted by these synthetic values.
data Peer = Peer
    { expectedSequence :: !W.Sequence, allocated :: !(Maybe Word32), identity :: !(Maybe Word32)
    , objects :: ![Word32], pending :: !(Maybe (Word32,Int)), queued :: ![(Word32,Maybe Word32)]
    , clockNow :: !Word32, powers :: ![Word32], motionCount :: !Int }

peerMain :: String -> IO ()
peerMain mode = do
    compressed <- BL.toStrict . Zlib.compress . BL.fromStrict <$> B.readFile "test/fixtures/protocol/adc-dictionary.json"
    sequence0 <- right (W.sequenceNumber 0)
    loop compressed Stream.empty (Peer sequence0 Nothing Nothing [] Nothing [] 0 [] 0)
  where
    send sequence0 bytes = do
        body <- right (W.payload bytes)
        B.hPut stdout (W.encodeFrame (W.frame sequence0 body))
        hFlush stdout
    loop compressed decoder prior = do
        ready <- hWaitForInput stdin 20
        if ready then do
            bytes <- B.hGetSome stdin 4096
            unless (B.null bytes) $ do
                let (events,next) = Stream.feed bytes decoder
                state <- foldM (respond compressed) prior [frame | Stream.Received _ frame <- events]
                loop compressed next state
        else do
            next <- periodic prior
            loop compressed decoder next
    periodic state = case pending state of
        Just (next,n) | n < (if mode == "adc-reactive" then 4 else 3) && mode /= "adc-timeout" -> do
            let sequence0 = expectedSequence state
                current = next-3600000+96000
                (executed,remaining) = partition ((<= current) . fst) (queued state)
            when (n == 0) (send sequence0 (wordsOf [70,123]))
            let buffer = if mode == "adc-malformed" then B.pack [1,0] else B.pack [2,57,122]
            send sequence0 (wordsOf [64,0,next] <> buffer)
            pure state {pending=Just (next+3600000,n+1),clockNow=current,queued=remaining
                ,powers=powers state ++ [value | (_,Just value) <- executed]
                ,motionCount=motionCount state + length [() | (_,Nothing) <- executed]}
        _ -> pure state
    respond compressed state frame
        | W.frameSequence frame /= expectedSequence state || B.null (W.payloadBytes (W.framePayload frame)) =
            send (expectedSequence state) B.empty >> pure state
        | otherwise = do
            let next = W.nextSequence (expectedSequence state)
                body = W.payloadBytes (W.framePayload frame)
                advanced = state {expectedSequence=next}
            -- A data response carries receipt before execution. The empty ACK
            -- below is the separate dispatch-completion notification.
            send next (wordsOf [71])
            (tag,_) <- right (W.decodeWord32 body)
            if tag == 1 then do
                (Identify.Request offset count,rest) <- right (Identify.decodeRequest body)
                check "one identification command per fixture frame" (B.null rest)
                encoded <- right (Identify.encodeResponse (Identify.Response offset
                    (B.take (fromIntegral count) (B.drop (fromIntegral offset) compressed))))
                send next encoded
                send next B.empty
                pure advanced
            else do
                fields <- integers body
                changed <- case fields of
                    [2] -> do
                        send next (wordsOf [5,if identity state == Nothing then 0 else 1,maybe 0 id (identity state),0,2])
                        pure advanced
                    [3,count] | allocated state == Nothing && count `elem` [1,3] -> pure advanced {allocated=Just count}
                    [60,0,1] | allocated state /= Nothing && null (objects state) -> pure advanced {objects=[0]}
                    [53,1,2,1200000,0,0,36000000] | objects state == [0] -> pure advanced {objects=[0,1]}
                    [6,2,3,4,0,24] | objects state == [0,1] -> pure advanced {objects=[0,1,2]}
                    [4,token] | Just (fromIntegral (length (objects state))) == allocated state && identity state == Nothing ->
                        pure advanced {identity=Just token}
                    [62,0,clock,12000,8,3600000,2,0,32760,4] | identity state /= Nothing && pending state == Nothing ->
                        pure advanced {pending=Just (clock+3600000,0)}
                    [320,2,12000000,4294967264,2,6000000,1,0] | objects state == [0,1,2] ->
                        allocate advanced 18000000 Nothing
                    [54,1,clock,value] | objects state == [0,1,2] && value <= 255 -> allocate advanced clock (Just value)
                    [62,0,0,0,0,0,0,0,0,0,12] | identity state /= Nothing && pending state /= Nothing -> do
                        -- The ACK above alone must not complete the host owner.
                        threadDelay 50000
                        when (mode == "adc-reactive") (check "shared peer finishes one motion and two PWM updates without pool overflow"
                            (null (queued state) && powers state == [255,0] && motionCount state == 1))
                        send next (wordsOf [13,0,30000000])
                        pure advanced {pending=Nothing}
                    [12] | identity state /= Nothing && pending state == Nothing -> do
                        send next (wordsOf [13,0,30000001])
                        pure advanced
                    _ -> fail ("unexpected ADC peer command: " ++ show fields)
                send next B.empty
                pure changed
    allocate state clock value = do
        check "commands reserve one of the two shared move records before their future event"
            (length (queued state) < 2 && clock > clockNow state)
        pure state {queued=sortOn fst (queued state ++ [(clock,value)])}
    integers bytes | B.null bytes = pure []
                   | otherwise = do
                        (value,rest) <- right (W.decodeWord32 bytes)
                        (value :) <$> integers rest
