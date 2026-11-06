-- Burst publication and counter-query handoffs against a bounded stepper model.
-- Author: Carter Schonwald
module MoveStreaming (run) where

import Control.Monad (foldM,unless)
import Data.ByteString qualified as B
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Host.Klipper.MoveReservations qualified as Moves
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Reservation qualified as R
import Fleetholm.Runtime.Delivery qualified as Delivery

data Motor
data Pool
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
emitted :: Show e => Either e (Link.Decision link) -> IO (Link.Output link)
emitted value = right value >>= \case Link.Emit output -> pure output; other -> fail (show other)

-- The first run is active, so its move record has already been freed. Remaining
-- runs occupy queued records. Pulses and record releases follow this model's
-- own clock; no host progress or reservation state enters it. This is an ideal
-- one-edge stepper profile, not a model of interrupt delay or mechanical motion.
data Peer = Peer !Int32 !Integer !S.Direction [[(S.Direction,Integer)]] [(S.Direction,Integer)] !Int

advance :: Integer -> Peer -> Peer
advance now (Peer position anchor direction runs trace peak) =
    let (done,remaining) = consume runs
        delta = sum [case d of S.Forward -> 1; S.Backward -> -1 | (d,_) <- done]
    in Peer (position+delta) anchor direction remaining (reverse done ++ trace) peak
  where
    consume [] = ([],[])
    consume (pulses:rest) = case span ((<=now) . snd) pulses of
        (done,[]) -> let (more,remaining) = consume rest in (done ++ more,remaining)
        (done,remaining) -> (done,remaining:rest)

accept :: Command.Tags device -> Integer -> B.ByteString -> Peer -> IO Peer
accept tags now bytes initial = decode bytes (advance now initial)
  where
    decode body peer | B.null body = pure peer
    decode body (Peer position anchor direction runs trace peak) = do
        (command,rest) <- right (Command.decode tags (Command.objectId 1) body)
        next <- case command of
            Command.SetDirection d -> pure (Peer position anchor d runs trace peak)
            Command.ResetClock low -> do
                check "stream initialization is the only reset" (null runs && null trace && anchor == 0)
                pure (Peer position (toInteger (C.wireValue low)) direction runs trace peak)
            Command.QueueSteps progression -> do
                let allocated = max 0 (length runs-1)+1
                    intervals = take (K.pulseCount progression)
                        (iterate (+ K.incrementTicks progression) (K.intervalTicks progression))
                    ticks = drop 1 (scanl (+) anchor intervals)
                check "the device has a free record at allocation, including immediate activation" (allocated <= 3)
                case ticks of
                    [] -> fail "decoded step run has no pulses"
                    firstTick:_ -> do
                        check "every streamed run arrives before its first pulse" (firstTick > now)
                        pure (Peer position (last ticks) direction (runs ++ [map (direction,) ticks]) trace (max peak allocated))
        decode rest next

publish :: C.Instant C.Host -> a -> W.Payload -> (B.ByteString -> IO result) -> Connection.Session link device a
    -> IO (Connection.Session link device a,result)
publish now metadata body dispatch connection = do
    owner <- right (Publish.begin Publish.Processed now (Outbox.enqueue body [] metadata Outbox.empty) connection)
    let (offered,writing) = Publish.run owner (Publish.service now Replay.Contiguous)
    output <- emitted offered
    check "publication request fits the model's 1 ms at 250 kbit/s, 8N1"
        (B.length (Link.bytes output) <= 25)
    (frame,rest) <- right (W.decodeFrame (Link.bytes output))
    check "publication emits one complete frame" (B.null rest)
    let (completed,submitted) = Publish.run writing (Publish.complete now (Link.identifier output) Link.Submitted)
    _ <- right completed
    result <- dispatch (W.payloadBytes (W.framePayload frame))
    let delivered = C.after (seconds (1/500)) now
        (received,settled) = Publish.run submitted (Publish.receive delivered
            (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) W.emptyPayload)))
    _ <- right received
    released <- maybe (fail "processed publication did not release the connection") pure (Publish.release settled)
    pure (released,result)

sample :: C.Instant C.Host -> a -> Int32 -> Connection.Session link device a
    -> IO (S.StepIndex Motor,Connection.Session link device a)
sample now metadata position connection = do
    owner <- right (Query.begin (Codec.StepperPosition (Command.objectId 1 :: Command.ObjectId Motor device))
        metadata now (C.after (seconds 1) now) connection)
    let (offered,writing) = Query.run owner (Query.service now Replay.Contiguous)
    output <- emitted offered
    check "position request fits the model's 1 ms wire budget" (B.length (Link.bytes output) <= 25)
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    check "counter sampling sends the selected motor's request"
        (W.payloadBytes (W.framePayload frame) == B.pack [16,1])
    let (completed,submitted) = Query.run writing (Query.complete now (Link.identifier output) Link.Submitted)
    _ <- right completed
    response <- right (W.payload (B.concat [W.encodeWord32 W.NativeBits 17,W.encodeWord32 W.NativeBits 1,
        W.encodeInt32 W.NativeBits position]))
    let frontier = W.nextSequence (W.frameSequence frame)
        delivered = C.after (seconds (1/500)) now
        reply = W.encodeFrame (W.frame frontier response)
        ack = W.encodeFrame (W.frame frontier W.emptyPayload)
    check "position response and ACK fit the model's 1 ms return wire budget" (B.length reply+B.length ack <= 25)
    let (received,answered) = Query.run submitted (Query.receive delivered reply)
    _ <- right received
    let (acknowledged,settled) = Query.run answered (Query.receive delivered ack)
    _ <- right acknowledged
    observation <- maybe (fail "position query did not produce a sample") pure (Query.result settled)
    released <- maybe (fail "position query did not release the connection") pure (Query.release settled)
    -- This fixture's raw counter origin is zero and direction mapping is normal.
    pure (S.stepIndex (toInteger (Codec.positionCount (Query.reading observation))),released)

run :: forall link device a. C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run base connection metadata = do
    tags <- right (Command.tags (Command.tag (-32)) (Command.tag 42) (Command.tag 320))
    tolerance <- right (K.maxEarlyTicks 0)
    let epoch = 1200000
        at ticks = C.after (seconds (fromInteger ticks/12000000)) base
        make (chunks,expected,anchor) interval = do
            let ticks = [anchor+interval,anchor+2*interval]
            compiled <- right (K.compress K.LatestEnd tolerance (C.tick anchor)
                [Pulse.request (C.tick tick) S.Forward () | tick <- ticks])
            check "one constant interval fragment produces one allocating run" (length compiled == 1)
            pure (chunks ++ compiled,expected ++ map (S.Forward,) ticks,last ticks)
    (chunks,expected,end) <- foldM make ([],[],epoch) (take 40 (cycle [120000,240000]))
    pool <- right (R.start 3 (C.tick 0))
    initialBody <- right (W.payload (Command.encode W.NativeBits tags (Command.objectId 1)
        (Command.ResetClock (C.wireTick (fromInteger epoch)))))
    (initialized,peer) <- publish base metadata initialBody
        (\bytes -> accept tags 12000 bytes (Peer 0 0 S.Forward [] [] 0)) connection
    (final,retired,queries,remainingPeer) <- loop tags at 24000 chunks (Moves.start (S.stepIndex 0)) pool initialized peer 0 0
    let Peer beforeDrain _ _ active _ _ = remainingPeer
        Peer count _ _ pending reversed peak = advance end remainingPeer
    check "returning all move records does not imply the final pulse occurred" (beforeDrain < 80 && not (null active))
    check "forty original runs pass through a three-slot pool without exceeding it"
        (retired == 40 && R.available final == 3 && peak == 3 && queries > 3)
    check "streamed firmware pulses preserve every compiled tick and direction"
        (count == 80 && null pending && reverse reversed == expected)
    putStrLn ("move streaming: 40 runs / 3 slots, " ++ show queries
        ++ " counter queries, repeated owner handoffs, full allocation peak and exact 80-pulse reconstruction passed")
    -- An independent connection branch is a separate experiment, not another
    -- owner of the polling experiment's physical pool.
    scheduleBaseline tags at connection initialBody chunks expected end
  where
    loop :: Command.Tags device -> (Integer -> C.Instant C.Host) -> Integer -> [K.Chunk Motor device ()]
        -> Moves.Stream Pool Motor device -> R.State Pool device -> Connection.Session link device a -> Peer
        -> Int -> Int -> IO (R.State Pool device,Int,Int,Peer)
    loop tags at now pending stream pool current peer retired queries
        | null pending && null (R.reservations pool) = pure (pool,retired,queries,peer)
        | now > 40000000 = fail "streaming experiment did not make bounded progress"
        | chunk:rest <- pending, R.available pool > 0 = do
            (ticket,registered,reserved) <- right (Moves.reserve chunk stream pool)
            body <- right (W.payload (B.concat (map (Command.encode W.NativeBits tags (Command.objectId 1))
                [Command.SetDirection (K.direction chunk),Command.QueueSteps (K.command chunk)])))
            (sent,nextPeer) <- publish (at now) metadata body (\bytes -> accept tags (now+12000) bytes peer) current
            -- Processed publication proves every handler in this single frame
            -- returned. It says nothing about that run's scheduled pulses.
            (_,processed) <- right (R.processed ticket reserved)
            loop tags at (now+24000) rest registered processed sent nextPeer retired queries
        | otherwise = do
            let nextTime = now+6000
                advanced@(Peer position _ _ queued _ _) = advance (nextTime+12000) peer
            check "refill retains motion ahead of execution until the source is exhausted"
                (null pending || not (null queued))
            (index,queried) <- sample (at nextTime) metadata position current
            (released,observed,freed) <- right (Moves.observe index stream pool)
            loop tags at (nextTime+24000) pending observed freed queried advanced (retired+length released) (queries+1)
    scheduleBaseline tags at original initialBody chunks expected end = do
        (initialized,peer) <- publish base metadata initialBody
            (\bytes -> accept tags 12000 bytes (Peer 0 0 S.Forward [] [] 0)) original
        let initial = Delivery.start (C.tick 0) (Delivery.pool (C.tick 0 :| [C.tick 0,C.tick 0]))
        (_,_,_,result) <- foldM (sendScheduled tags at) (24000,initial,initialized,peer) chunks
        let Peer count _ _ pending reversed peak = advance end result
        check "schedule-based admission preserves the same pulses within the same pool"
            (count == 80 && null pending && reverse reversed == expected && peak == 3)
        putStrLn "move streaming baseline: same 40 runs / 3 slots, no counter queries, full allocation peak and exact 80-pulse reconstruction passed"
    sendScheduled tags at (now,planned,current,peer) chunk = do
        let firstPulse = C.tickCount (K.anchor chunk)+K.intervalTicks (K.command chunk)
        window <- right (Delivery.window (C.tick (now+12000)) (C.tick (firstPulse-1)))
        -- Under THIS ideal timer model the previous run's last pulse loads the
        -- next queued record. Late-arriving idle work loads during dispatch.
        -- Thus max(arrival,anchor) is a release bound. This is not a derived
        -- bound for every actual firmware stepping mode or interrupt delay.
        (admitted,nextPlan) <- right (Delivery.admit planned
            (Delivery.job window (Delivery.SlotUntil (K.anchor chunk)) chunk))
        let arrival = C.tickCount (Delivery.arrivesAt admitted)
        body <- right (W.payload (B.concat (map (Command.encode W.NativeBits tags (Command.objectId 1))
            [Command.SetDirection (K.direction chunk),Command.QueueSteps (K.command chunk)])))
        (sent,nextPeer) <- publish (at (arrival-12000)) metadata body (\bytes -> accept tags arrival bytes peer) current
        pure (arrival+12000,nextPlan,sent,nextPeer)
