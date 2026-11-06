-- Author: Carter Schonwald
module UARTExchange (run, Peer, initialPeer, interpret, envelope) where

import Control.Monad (forM_, unless)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.State.Strict qualified as State
import Data.Bits
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Word (Word8, Word32)
import Fleetholm.Backend.Klipper.TMCUART qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Driver.TMC2209 qualified as Chip
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Driver.TMC2209 qualified as Driver
import Fleetholm.Runtime.Klipper.UART qualified as UART
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Stream qualified as Stream

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: Codec.Bus device -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run bus now connection metadata = do
    slave <- right (Chip.address 0)
    let request = Chip.Read slave Chip.InterfaceCounter
        deadline = C.after (seconds 5) now
        begin = UART.begin bus request metadata now deadline connection
        raw = B.pack [5,255,2,0,0,0,17,99] -- Transport owner leaves chip CRC interpretation to its client.
        reply = envelope bus raw
    owner <- right begin
    check "invalid exchange deadline rejected" (isLeft (UART.begin bus request metadata now now connection))
    (output,writing,frame) <- issue now owner
    check "pending exchange retains connection ownership" (case UART.release writing of Nothing -> True; _ -> False)
    let at = C.after (seconds (1/1000)) (Link.finishes output)
        receive sequence' body state = do
            payload <- right (W.payload body)
            let (result,next) = UART.run state (UART.receive at (W.encodeFrame (W.frame sequence' payload)))
            _ <- right result
            pure next
    old <- receive (W.frameSequence frame) reply writing
    check "queued pre-ACK response cannot satisfy this request" (UART.result old == Nothing)
    -- Reply may arrive before the local physical-write callback. Both obligations
    -- must settle before this owner releases the connection.
    answered <- receive (W.nextSequence (W.frameSequence frame)) reply old
    check "reply does not consume the physical-write callback" (UART.result answered == Nothing)
    shutdown <- receive (W.nextSequence (W.frameSequence frame)) (B.pack [19,7]) answered
    shutdownDone <- complete at output Link.Written shutdown
    check "shutdown invalidates the UART answer while allowing its callback to settle"
        (UART.result shutdownDone == Nothing && UART.nextWake shutdownDone == Nothing
            && case UART.release shutdownDone of Nothing -> True; _ -> False)
    let (blockedByShutdown,_) = UART.run shutdownDone (UART.service at Replay.Contiguous)
    check "UART service exposes the connection failure"
        (case blockedByShutdown of Left (UART.Transport (Connection.Unavailable (Connection.DeviceShutdown _))) -> True; _ -> False)
    finished <- complete at output Link.Written answered
    check "matching UART completion yields exactly its bytes" (UART.result finished == Just raw)
    released <- maybe (fail "successful UART exchange did not release") pure (UART.release finished)
    check "exchange retains the identified connection and settles transport obligations"
        (Connection.dictionary released == Connection.dictionary connection
            && Connection.inFlight released == 0 && not (Connection.writePending released)
            && UART.nextWake finished == Nothing)
    let (later,stillDone) = UART.run finished (UART.service (C.after (seconds 6) now) Replay.Contiguous)
    check "successful exchange has no residual deadline" (later == Right Link.NoOutput && UART.result stillDone == Just raw)
    -- A subsequent write uses the next sequence on the very same connection.
    next <- right (UART.begin bus (Chip.WriteChopper slave 0x20000053) metadata at (C.after (seconds 5) at) released)
    (writeOutput,writeOwner,writeFrame) <- issue at next
    check "next UART transaction retains the link sequence" (W.frameSequence writeFrame == W.nextSequence (W.frameSequence frame))
    writeDone <- complete (Link.finishes writeOutput) writeOutput Link.Written writeOwner
    writeBody <- right (W.payload (envelope bus B.empty))
    let (writeReceived,writeFinished) = UART.run writeDone (UART.receive (Link.finishes writeOutput)
            (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence writeFrame)) writeBody)))
    _ <- right writeReceived
    check "empty UART completion is a write result" (UART.result writeFinished == Just B.empty)
    -- The firmware frames each response separately; a transport read can
    -- contain several frames, or end anywhere inside one.
    settled <- complete (Link.finishes output) output Link.Written writing
    let responseBodies = [B.pack [10,3,99],envelope (Codec.bus 200) raw,reply,B.pack [11,0]]
    framed <- traverse (\body -> W.encodeFrame . W.frame (W.nextSequence (W.frameSequence frame)) <$> right (W.payload body)) responseBodies
    let input = B.concat framed
    forM_ [0..B.length input] $ \split -> do
        let (firstResult,partial) = UART.run settled (UART.receive at (B.take split input))
            (secondResult,allReceived) = UART.run partial (UART.receive at (B.drop split input))
        firstNotices <- right firstResult
        secondNotices <- right secondResult
        check "interleaved response frames survive every transport read split"
            (UART.result allReceived == Just raw && UART.failure allReceived == Nothing
                && [body | Connection.Unparsed body <- firstNotices ++ secondNotices] == responseBodies)
    trailing <- receive (W.nextSequence (W.frameSequence frame)) (reply <> B.singleton 10) settled
    check "trailing bytes inside a UART response frame cannot publish success"
        (UART.failure trailing /= Nothing && UART.result trailing == Nothing
            && case UART.release trailing of Nothing -> True; _ -> False)
    -- An ACK alone retires the host command but does not finish the UART.
    acknowledged <- receive (W.nextSequence (W.frameSequence frame)) B.empty settled
    let (waiting,waitingOwner) = UART.run acknowledged (UART.service (C.after (seconds 1) now) Replay.Contiguous)
    check "ACK without completion emits no fresh UART transaction"
        (waiting == Right Link.NoOutput && UART.result waitingOwner == Nothing && UART.nextWake waitingOwner == Just deadline)
    _ <- expired deadline waitingOwner
    -- Missing host acknowledgement uses the existing byte-identical link replay.
    wake <- maybe (fail "unaccepted command has no replay wake") pure (UART.nextWake settled)
    (replayOutput,replaying,replayedFrame) <- issue wake settled
    check "link replay retains the UART command identity" (replayedFrame == frame)
    replayDone <- complete (Link.finishes replayOutput) replayOutput Link.Written replaying
    replayBody <- right (W.payload reply)
    let (replayedResult,recovered) = UART.run replayDone (UART.receive (Link.finishes replayOutput)
            (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) replayBody)))
    _ <- right replayedResult
    check "UART completion after link replay finishes the original operation" (UART.result recovered == Just raw)
    -- Deadline also bounds a missing physical callback. Late response and callback
    -- may settle transport, but cannot revive the expired operation.
    stopped <- expired deadline writing
    lateBody <- right (W.payload reply)
    let (late,lateOwner) = UART.run stopped (UART.receive deadline
            (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) lateBody)))
    _ <- right late
    drained <- complete deadline output Link.Written lateOwner
    check "late completion remains quarantined after expiry"
        (UART.result drained == Nothing && case UART.release drained of Nothing -> True; _ -> False)
    let (regressed,_) = UART.run drained (UART.service now Replay.Contiguous)
    check "failed exchange still respects shared monotone time" (isLeft regressed)
    malformed <- receive (W.nextSequence (W.frameSequence frame)) (envelope bus B.empty) settled
    check "wrong response length fails rather than completing a read" (UART.failure malformed /= Nothing && UART.result malformed == Nothing)
    failedWrite <- complete at output Link.Failed answered
    check "failed local write cannot release a healthy exchange despite a received reply"
        (UART.failure failedWrite == Just UART.WriteFailed && UART.result failedWrite == Nothing)
    driverProgram bus now connection metadata

data Peer = Peer { chopper :: !Word32, counter :: !Word8, operations :: !Int }

initialPeer :: Peer
initialPeer = Peer 0x10000053 255 0

-- The driver callback runs each operation through the same connection. The
-- peer consumes emitted bytes, not the Request passed to the callback.
driverProgram :: forall link device a. Codec.Bus device -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
driverProgram bus now connection metadata = do
    slave <- right (Chip.address 0)
    let exchange :: Chip.Request -> State.StateT (Connection.Session link device a,C.Instant C.Host,Peer) IO (Either String B.ByteString)
        exchange command = do
            (transport,at,peer) <- State.get
            (raw,released,finished,nextPeer) <- liftIO $ do
                owner <- right (UART.begin bus command metadata at (C.after (seconds 5) at) transport)
                (output,writing,frame) <- issue at owner
                (response,nextPeer) <- interpret bus peer (W.payloadBytes (W.framePayload frame))
                let finished = C.after (seconds (1/1000)) (Link.finishes output)
                settled <- complete finished output Link.Written writing
                body <- right (W.payload (envelope bus response))
                let (received,answered) = UART.run settled (UART.receive finished
                        (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) body)))
                _ <- right received
                raw <- maybe (fail "driver callback has no UART result") pure (UART.result answered)
                released <- maybe (fail "driver callback did not release connection") pure (UART.release answered)
                pure (raw,released,finished,nextPeer)
            State.put (released,finished,nextPeer)
            pure (Right raw)
    (outcome,(released,_,peer)) <- State.runStateT
        (Driver.run slave exchange (Driver.configureEdges Chip.BothEdges))
        (connection,now,initialPeer)
    verified <- right outcome
    check "driver operation traverses the configured connection and preserves unrelated register bits"
        (Driver.verifiedChopper verified == 0x30000053 && chopper peer == 0x30000053
            && counter peer == 0 && operations peer == 5)
    check "whole register operation returns the original identified transport without pending writes"
        (Connection.dictionary released == Connection.dictionary connection
            && Connection.inFlight released == 0 && not (Connection.writePending released))

interpret :: Codec.Bus device -> Peer -> B.ByteString -> IO (B.ByteString,Peer)
interpret bus peer bytes = do
    (tag,afterTag) <- right (W.decodeWord32 bytes)
    (oid,afterOid) <- right (W.decodeWord32 afterTag)
    check "UART peer receives the allocated bus and send command" (tag == 7 && oid == fromIntegral (Codec.busNumber bus))
    (size,body) <- maybe (fail "UART peer missing buffer length") pure (B.uncons afterOid)
    let (packed,tail') = B.splitAt (fromIntegral size) body
        bits = [testBit byte i | byte <- B.unpack packed,i <- [0..7]]
        characters = case size of 5 -> 4; 10 -> 8; _ -> 0
        unpack index = foldl' (\value offset -> if bits !! (10*index+offset+1) then setBit value offset else value) 0 [0..7]
    check "UART peer receives a complete read or write frame"
        (characters > 0 && B.length packed == fromIntegral size && B.length tail' == 1)
    check "UART peer checks each start and stop bit"
        (all (\i -> not (bits !! (10*i)) && bits !! (10*i+9)) [0..characters-1])
    let packet = B.pack [unpack i | i <- [0..characters-1]]
    check "UART peer checks extended sync, address and chip CRC"
        (B.take 2 packet == B.pack [245,0] && Chip.crc8 (B.init packet) == B.last packet)
    let next = peer {operations=operations peer+1}
        reply register value = let body' = B.pack ([5,255,register] ++ [fromIntegral (value `shiftR` n) | n <- [24,16,8,0]])
            in body' `B.snoc` Chip.crc8 body'
    case (characters,B.index packet 2,B.head tail') of
        (4,2,10) -> pure (reply 2 (fromIntegral (counter peer) :: Word32),next)
        (4,108,10) -> pure (reply 108 (chopper peer),next)
        (8,236,0) -> pure (B.empty,next
            {chopper=B.foldl' (\value byte -> value `shiftL` 8 .|. fromIntegral byte) 0 (B.take 4 (B.drop 3 packet))
            ,counter=counter peer+1})
        other -> fail ("UART peer received an unsupported register command: " ++ show other)

issue :: C.Instant C.Host -> UART.Session link device a -> IO (Link.Output link,UART.Session link device a,W.Frame)
issue now owner = do
    let (serviced,next) = UART.run owner (UART.service now Replay.Contiguous)
    output <- right serviced >>= \case
        Link.Emit value -> pure value
        other -> fail ("expected UART output, got " ++ show other)
    let (events,_) = Stream.feed (Link.bytes output) Stream.empty
    frame <- case [value | Stream.Received _ value <- events] of
        [value] -> pure value
        _ -> fail "expected one UART frame"
    pure (output,next,frame)

complete :: C.Instant C.Host -> Link.Output link -> Link.Completion -> UART.Session link device a -> IO (UART.Session link device a)
complete now output completion owner = do
    let (result,next) = UART.run owner (UART.complete now (Link.identifier output) completion)
    _ <- right result
    pure next

expired :: C.Instant C.Host -> UART.Session link device a -> IO (UART.Session link device a)
expired deadline owner = do
    let (result,next) = UART.run owner (UART.service deadline Replay.Contiguous)
    check "deadline expires at equality and preserves ownership"
        (result == Left (UART.Exchange (UART.Expired deadline)) && UART.failure next == Just (UART.Expired deadline)
            && UART.nextWake next == Nothing && case UART.release next of Nothing -> True; _ -> False)
    pure next

envelope :: Codec.Bus device -> B.ByteString -> B.ByteString
envelope bus raw = B.concat [B.singleton 8,W.encodeWord32 W.NativeBits (fromIntegral (Codec.busNumber bus))
    ,B.singleton (fromIntegral (B.length packed)),packed]
  where
    bits = concat [[False] ++ [testBit byte i | i <- [0..7]] ++ [True] | byte <- B.unpack raw]
    packed = B.pack (groups bits)
    groups [] = []
    groups rest = let (chunk,remaining) = splitAt 8 rest
        in foldl' (\value (i,on) -> if on then setBit value i else value) 0 (zip [0..7] chunk) : groups remaining
