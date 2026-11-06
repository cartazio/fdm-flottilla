{-# LANGUAGE OverloadedStrings #-}
-- Connected configuration witness; the peer implements only the fixture's
-- control commands. It is not a physical device model or a host startup API.
-- Author: Carter Schonwald
module ConfigurationStartup (run, Peer, initial, execute, configuredUart, configuredStepper, receive, stepClock, expectedSequence, armedMotors, triggerReason, samplingGroup) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Data.Either (isLeft)
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic (Report (..), Located (..))
import Fleetholm.Config.Klipper qualified as SourceConfig
import Fleetholm.Host.Configuration.Stepper qualified as StepperFrontend
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Stream qualified as Stream
import ConfigureChecks qualified
import UARTExchange qualified

-- Object allocation/finalization rules come from src/basecmd.c; stepper
-- fields and clock initialization come from src/stepper.c at the pinned revision.
-- UART setup fields come from src/tmcuart.c at the same revision.
data Motor = Motor Word32 Word32 Word32 Word32 (Maybe Word32) deriving (Eq,Show)
data Uart = Uart Word32 Word32 Word32 Word32 deriving (Eq,Show)
data Endstop = Endstop Word32 Word32 (Maybe Word32) deriving (Eq,Show)
-- This peer implements explicit triggers with no sampled switch or timeout
-- scheduler. Connected tests either cancel before the first report timer or
-- finish a short motion within the initial lease while withholding reports.
-- They admit timer fields but do not test timer-driven switch detection here.
data Trigger = Trigger Bool Word32 [Word32] deriving (Eq,Show)
data Peer = Peer
    { expected :: W.Sequence, capacity :: Maybe Word32
    , motors :: Map.Map Word32 Motor, uarts :: Map.Map Word32 Uart
    , endstops :: Map.Map Word32 Endstop
    , triggers :: Map.Map Word32 Trigger
    , identity :: Maybe Word32, executions :: Int
    } deriving (Eq,Show)

expectedSequence :: Peer -> W.Sequence
expectedSequence = expected

initial :: W.Sequence -> Peer
initial sequence' = Peer sequence' Nothing Map.empty Map.empty Map.empty Map.empty Nothing 0

armedMotors :: Word32 -> Peer -> [Word32]
armedMotors oid peer = case Map.lookup oid (triggers peer) of
    Just (Trigger True _ attached) -> attached
    _ -> []

triggerReason :: Word32 -> Peer -> Maybe Word32
triggerReason oid peer = case Map.lookup oid (triggers peer) of
    Just (Trigger False why _) -> Just why
    _ -> Nothing

samplingGroup :: Word32 -> Peer -> Maybe Word32
samplingGroup oid peer = case Map.lookup oid (endstops peer) of
    Just (Endstop _ _ target) -> target
    _ -> Nothing

configuredUart :: Word32 -> Peer -> Bool
configuredUart oid peer = identity peer /= Nothing && Map.member oid (uarts peer)

configuredStepper :: Word32 -> Peer -> Bool
configuredStepper oid peer = identity peer /= Nothing && Map.member oid (motors peer)

stepClock :: Word32 -> Peer -> Maybe Word32
stepClock oid peer = case Map.lookup oid (motors peer) of
    Just (Motor _ _ _ _ clock) -> clock
    Nothing -> Nothing

-- The frame sequence, not idempotence of configuration commands, prevents
-- re-execution after a lost ACK. A repeated allocate/configure would fail.
receive :: W.Frame -> Peer -> Either String (W.Frame,Peer)
receive frame peer
    | W.frameSequence frame /= expected peer = Right (W.frame (expected peer) W.emptyPayload,peer)
    | otherwise = do
        fields <- integers (W.payloadBytes (W.framePayload frame))
        (response,changed) <- execute fields peer
        body <- first show (W.payload response)
        let next = changed { expected = W.nextSequence (expected peer), executions = executions peer+1 }
        pure (W.frame (expected next) body,next)
  where
    integers bytes | B.null bytes = Right []
                   | otherwise = do
                        (value,rest) <- first show (W.decodeWord32 bytes)
                        (value :) <$> integers rest

-- Fixed tags deliberately come from the independent fixture specification,
-- not the host's configuration decoder. Exactly one command per test frame.
execute :: [Word32] -> Peer -> Either String (B.ByteString,Peer)
execute fields peer = case fields of
    [2] -> let (ready,token,count) = case identity peer of
                    Nothing -> (0,0,0)
                    Just value -> (1,value,64)
           in Right (B.concat (map (W.encodeWord32 W.NativeBits) [5,ready,token,0,count]),peer)
    [3,count] | capacity peer == Nothing && count <= 255 ->
        Right (B.empty,peer { capacity = Just count })
    [6,oid,step,direction,edge,width]
        | unused oid, step < 16, direction < 16
        , edge `elem` [0,1,maxBound] ->
            Right (B.empty,peer { motors = Map.insert oid (Motor step direction edge width Nothing) (motors peer) })
    [9,oid,rx,pull,tx,period]
        | unused oid, rx < 16, tx < 16
        , pull <= 1, period > 0 ->
            Right (B.empty,peer { uarts = Map.insert oid (Uart rx pull tx period) (uarts peer) })
    [20,oid,pin,pull] | unused oid, pin < 16, pull <= 1 ->
        Right (B.empty,peer {endstops=Map.insert oid (Endstop pin pull Nothing) (endstops peer)})
    [21,oid,_,_,0,_,_,_,_] | Just (Endstop pin pull _) <- Map.lookup oid (endstops peer) ->
        Right (B.empty,peer {endstops=Map.insert oid (Endstop pin pull Nothing) (endstops peer)})
    [21,oid,_,sample,count,rest,high,target,why]
        | Just (Endstop pin pull _) <- Map.lookup oid (endstops peer)
        , Map.member target (triggers peer), count > 0, count <= 255
        , count == 1 || sample > 0, rest > 0, high <= 1, why <= 255 ->
            Right (B.empty,peer {endstops=Map.insert oid (Endstop pin pull (Just target)) (endstops peer)})
    -- This fixture's switch is idle and electrically high. It implements no
    -- sampling/trigger behavior; pull-up configuration is not a measurement.
    [22,oid] | identity peer /= Nothing, Just (Endstop _ _ target) <- Map.lookup oid (endstops peer) ->
        Right (B.concat (map (W.encodeWord32 W.NativeBits) [23,oid,maybe 0 (const 1) target,0,1]),peer)
    [24,oid] | unused oid ->
        Right (B.empty,peer {triggers=Map.insert oid (Trigger False 0 []) (triggers peer)})
    [25,oid,_,_,why] | Map.member oid (triggers peer), why <= 255 ->
        Right (B.empty,peer {triggers=Map.insert oid (Trigger True 0 []) (triggers peer)})
    [26,oid,_] | Map.member oid (triggers peer) -> Right (B.empty,peer)
    [28,motor,oid] | Map.member motor (motors peer)
        , Just (Trigger active why attached) <- Map.lookup oid (triggers peer)
        , all (\(Trigger _ _ members) -> motor `notElem` members) (triggers peer) ->
            Right (B.empty,peer {triggers=Map.insert oid (Trigger active why (motor:attached)) (triggers peer)})
    [27,oid,requested] | Just (Trigger active prior attached) <- Map.lookup oid (triggers peer), requested <= 255 ->
        let why = if active then requested else prior
            remaining = if active then [] else attached
        in Right (B.concat (map (W.encodeWord32 W.NativeBits) [29,oid,0,why,0])
            ,peer {triggers=Map.insert oid (Trigger False why remaining) (triggers peer)})
    [4,token] | identity peer == Nothing -> Right (B.empty,peer { identity = Just token })
    [320,oid,tick] | Just (Motor step direction edge width _) <- Map.lookup oid (motors peer) ->
        Right (B.empty,peer { motors = Map.insert oid (Motor step direction edge width (Just tick)) (motors peer) })
    _ -> Left ("configuration peer rejected command/state: " ++ show (fields,peer))
  where
    unused oid = identity peer == Nothing && maybe False (oid <) (capacity peer)
        && Map.notMember oid (motors peer) && Map.notMember oid (uarts peer) && Map.notMember oid (endstops peer)
        && Map.notMember oid (triggers peer)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

type State connection device = (Connection.Session connection device (Either Configure.Attempt String),Peer,Clock.Instant Clock.Host)

run :: Dictionary.Dictionary -> W.Sequence -> Clock.Instant Clock.Host
    -> Connection.Session connection device (Either Configure.Attempt String)
    -> IO (State connection device,Image.Binding actuator device)
run dictionary sequence' now session = do
    ConfigureChecks.run dictionary now session
    tags <- right (Config.resolve dictionary)
    let token = Config.identity 0x12345678 -- Fixture token; no identity policy selected.
        peer0 = initial sequence'
        Report _ source = SourceConfig.parse "startup-actuator.cfg"
            "[actuator]\nstep_pin: PA3\ndir_pin: PA7\nstep_pulse_duration: 0.000002\n"
    document <- right source
    let Report _ elaborated = StepperFrontend.stepper "mcu" (seconds (2/1000000)) "actuator" document
    spec <- right elaborated
    let atSource = SourceConfig.origin document
        uart = Image.Uart (Located atSource "driver-uart") (Image.SingleWire (Located atSource "PA5")) True
            (Located atSource (seconds (1/40000)))
        Report warnings compiled = Image.compile atSource dictionary Stepper.RoundUpNominal token
            ((,) <$> Image.stepper spec <*> Image.uart uart)
    image <- right compiled
    check "exact nominal startup pulse needs no rounding warning" (null warnings)
    let plan = Configure.fromImage 4 image
        deadline = Clock.after (seconds 5) now
    check "configuration deadline must follow start"
        (isLeft (Configure.begin plan Configure.RequireUnconfigured now now session))
    owner <- right (Configure.begin plan Configure.RequireUnconfigured now deadline session)
    check "configuration does not expose a connection before establishment" (case Configure.release owner of Nothing -> True; _ -> False)
    earlyStatus tags now owner
    (finished,peer,at) <- drive True now owner peer0 0 False
    result <- maybe (fail "configuration owner completed without a result") pure (Configure.result finished)
    check "runtime owner verifies identity and reserves move capacity"
        (result == Configure.Established Configure.Created (Config.Status True token False 64) 60)
    check "configuration establishes exactly the requested object image"
        (capacity peer == Just 2 && motors peer == Map.singleton 0 (Motor 3 7 0 24 Nothing)
            && uarts peer == Map.singleton 1 (Uart 5 1 5 300) && executions peer == 8)
    released <- maybe (fail "successful owner retains connection") pure (Configure.release finished)
    UARTExchange.run (snd (Image.bindings image)) at released (Right "uart-exchange")
    -- A separate immutable branch exercises attachment without reallocation.
    -- A distinct initialization value makes restart-before-initialize observable.
    initialize <- right (W.payload (Image.encode (fst (Image.bindings image)) (Command.ResetClock (Clock.wireTick 42))))
    attaching <- right (Configure.begin (plan {Configure.initialize=[initialize]}) Configure.AttachMatching at (Clock.after (seconds 5) at) released)
    (attached,existing,_) <- drive False at attaching peer 0 False
    check "matching attachment runs compiled restart before common initialization"
        (Configure.result attached == Just (Configure.Established Configure.Attached (Config.Status True token False 64) 60)
            && executions existing == executions peer+4 && motors existing == Map.singleton 0 (Motor 3 7 0 24 (Just 42))
            && uarts existing == uarts peer)
    pure ((released,peer,at),fst (Image.bindings image))

-- A previously queued status can carry the current frontier without accepting
-- the new query. Sending a query alone does not make that status its response.
earlyStatus :: Config.Tags device -> Clock.Instant Clock.Host -> Configure.Session connection device String -> IO ()
earlyStatus tags now owner = do
    let (sent,writing) = Configure.run owner (Configure.service now Replay.Contiguous)
    output <- right sent >>= \case
        Link.Emit value -> pure value
        other -> fail ("expected initial query: " ++ show other)
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    body <- right (W.payload (Config.encodeStatus tags (Config.Status True (Config.identity 0x12345678) False 64)))
    let old = W.encodeFrame (W.frame (W.frameSequence frame) body)
        (received,observed) = Configure.run writing (Configure.receive (Link.finishes output) old)
    _ <- right received
    check "a status that does not acknowledge this phase's query cannot select its branch"
        (Configure.failure observed == Nothing && Configure.result observed == Nothing)

-- This driver knows only framing and fault injection. The library owner chooses
-- commands, phases and retry deadlines; responses follow the peer's actual state.
drive :: Bool -> Clock.Instant Clock.Host -> Configure.Session connection device String -> Peer -> Int -> Bool
    -> IO (Configure.Session connection device String,Peer,Clock.Instant Clock.Host)
drive faults now owner peer queries lostSetup
    | Just _ <- Configure.result owner = pure (owner,peer,now)
    | otherwise = do
        let (serviced,next) = Configure.run owner (Configure.service now Replay.Contiguous)
        decision <- right serviced
        case decision of
            Link.Emit output -> do
                let (events,_) = Stream.feed (Link.bytes output) Stream.empty
                frame <- case [value | Stream.Received _ value <- events] of
                    [value] -> pure value
                    _ -> fail "expected exactly one configuration frame"
                (reply,applied) <- right (receive frame peer)
                let bytes = W.payloadBytes (W.framePayload frame)
                    query = bytes == B.singleton 2
                    queryCount = queries + if query then 1 else 0
                    dropStatus = faults && query && queryCount `elem` [1,3]
                    dropAck = faults && B.take 1 bytes == B.singleton 6 && not lostSetup
                    delivered = if dropStatus then W.frame (expected applied) W.emptyPayload else reply
                    at = Clock.after (seconds (1/1000)) (Link.finishes output)
                    (completion,completed) = Configure.run next
                        (Configure.complete (Link.finishes output) (Link.identifier output) Link.Written)
                _ <- right completion
                if dropAck then drive faults at completed applied queryCount True else do
                    let (received,acknowledged) = Configure.run completed (Configure.receive at (W.encodeFrame delivered))
                    _ <- right received
                    drive faults at acknowledged applied queryCount lostSetup
            Link.NoOutput -> do
                wake <- maybe (fail "configuration stalled without a wake or result") pure (Configure.nextWake next)
                check "configuration wake advances time" (wake > now)
                drive faults wake next peer queries lostSetup
            other -> fail ("unexpected configuration driver decision: " ++ show other)
