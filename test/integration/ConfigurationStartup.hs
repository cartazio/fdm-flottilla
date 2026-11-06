{-# LANGUAGE OverloadedStrings #-}
-- Connected configuration witness; the peer implements only the fixture's
-- control commands. It is not a physical device model or a host startup API.
-- Author: Carter Schonwald
module ConfigurationStartup (run, Peer, receive, stepClock) where

import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.Map.Strict qualified as Map
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Stream qualified as Stream

-- Object allocation/finalization rules come from src/basecmd.c; stepper
-- fields and clock initialization come from src/stepper.c at the pinned revision.
data Motor = Motor Word32 Word32 Word32 Word32 (Maybe Word32) deriving (Eq,Show)
data Peer = Peer
    { expected :: W.Sequence, capacity :: Maybe Word32
    , motors :: Map.Map Word32 Motor, identity :: Maybe Word32, executions :: Int
    } deriving (Eq,Show)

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
        | Just count <- capacity peer, oid < count, Map.notMember oid (motors peer)
        , identity peer == Nothing, step < 16, direction < 16
        , edge `elem` [0,1,maxBound] ->
            Right (B.empty,peer { motors = Map.insert oid (Motor step direction edge width Nothing) (motors peer) })
    [4,token] | identity peer == Nothing -> Right (B.empty,peer { identity = Just token })
    [320,oid,tick] | Just (Motor step direction edge width _) <- Map.lookup oid (motors peer) ->
        Right (B.empty,peer { motors = Map.insert oid (Motor step direction edge width (Just tick)) (motors peer) })
    _ -> Left ("configuration peer rejected command/state: " ++ show (fields,peer))

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

type State connection device = (Connection.Session connection device String,Peer,Clock.Instant Clock.Host)

run :: Dictionary.Dictionary -> W.Sequence -> Clock.Instant Clock.Host
    -> Connection.Session connection device String -> IO (State connection device)
run dictionary sequence' now session = do
    tags <- right (Config.resolve dictionary)
    stepperTag <- right (Stepper.resolve dictionary)
    rate <- right (Dictionary.clockRate dictionary)
    step <- right (Stepper.pin dictionary "PA3")
    direction <- right (Stepper.pin dictionary "PA7")
    width <- right (Stepper.quantizePulse Stepper.RoundUpNominal rate (seconds (2/1000000)))
    let setup = Stepper.Setup (Command.objectId 3) step direction Stepper.Rising width
        control = Config.encodeCommand tags
        token = Config.identity 0x12345678 -- Fixture token; no identity policy selected.
        initial = (session,Peer sequence' Nothing Map.empty Nothing 0,now)
    (queried,before) <- transact False "initial-config-query" (control Config.GetConfig) initial
    status tags before (Config.Status False (Config.identity 0) False 0)
    (allocated,_) <- transact False "allocate-objects" (control (Config.AllocateOids 4)) queried
    (configured,_) <- transact True "configure-stepper" (Stepper.encode stepperTag setup) allocated
    (finalized,_) <- transact False "finalize-configuration" (control (Config.FinalizeConfig token)) configured
    (result@(_,peer,_),after) <- transact False "verify-configuration" (control Config.GetConfig) finalized
    status tags after (Config.Status True token False 64)
    check "configuration establishes exactly the requested object image"
        (capacity peer == Just 4 && motors peer == Map.singleton 3 (Motor 3 7 0 24 Nothing)
            && executions peer == 5)
    pure result
  where
    status tags responses wanted = case responses of
        [bytes] -> do
            (actual,suffix) <- right (Config.decodeStatus tags bytes)
            check "configuration status reflects executed setup" (actual == wanted && B.null suffix)
        _ -> fail "expected one configuration status response"

transact :: Bool -> String -> B.ByteString -> State connection device
    -> IO (State connection device,[B.ByteString])
transact loseAck label bytes (session,peer,now) = do
    body <- right (W.payload bytes)
    let (sent,writing) = Connection.run session (Connection.send now body [] label)
    output <- emitted sent
    (frame,suffix) <- right (W.decodeFrame (Link.bytes output))
    check "configuration occupies one frame on the existing sequence"
        (B.null suffix && W.frameSequence frame == expected peer)
    completed <- complete writing output
    (response,applied) <- right (receive frame peer)
    (ready,reply,settled,at) <- if not loseAck
        then pure (completed,response,applied,Link.finishes output)
        else do
            wake <- maybe (fail "lost configuration ACK has no retry wake") pure (Connection.nextWake completed)
            let (retried,replaying) = Connection.run completed (Connection.service wake Replay.Contiguous)
            replayed <- emitted retried
            let (events,_) = Stream.feed (Link.bytes replayed) Stream.empty
            duplicate <- case [value | Stream.Received _ value <- events] of
                [value] -> pure value
                _ -> fail "expected one replayed configuration frame"
            check "configuration replay retains the original frame" (duplicate == frame)
            (ack,unchanged) <- right (receive duplicate applied)
            check "lost ACK does not execute object allocation twice" (unchanged == applied)
            finished <- complete replaying replayed
            pure (finished,ack,unchanged,Link.finishes replayed)
    let receivedAt = Clock.after (seconds (1/1000)) at
        (received,acknowledged) = Connection.run ready (Connection.receive receivedAt (W.encodeFrame reply))
    notices <- right received
    check "configuration acknowledgement preserves command identity and releases credit"
        ([value | Connection.LinkNotice (Link.Accepted _ value) <- notices] == [label]
            && Connection.inFlight acknowledged == 0)
    pure ((acknowledged,settled,receivedAt),[value | Connection.Unparsed value <- notices])
  where
    emitted result = right result >>= \case
        Link.Emit output -> pure output
        other -> fail ("expected configuration output: " ++ show other)
    complete active output = do
        let (result,next) = Connection.run active
                (Connection.complete (Link.finishes output) (Link.identifier output) Link.Written)
        _ <- right result
        pure next
