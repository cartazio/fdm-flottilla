-- Author: Carter Schonwald
module HandleTransport (run) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Concurrent (forkFinally, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, bracket, try)
import Control.Monad (foldM, unless)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Identify qualified as Identify
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RT
import Fleetholm.Runtime.Stream qualified as Stream
import Fleetholm.Runtime.Transmission qualified as Transmission
import Fleetholm.Runtime.Transport.Handle qualified as Port
import System.IO
import System.Process (createPipe)
import System.Timeout (timeout)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    hPutStrLn stderr "handle transport: starting native pipe identification"
    finished <- timeout 10000000 $ bracket createPipe closePair $ \(hostRead,peerWrite) ->
        bracket createPipe closePair $ \(peerRead,hostWrite) -> do
            mapM_ (\handle -> hSetBinaryMode handle True >> hSetBuffering handle NoBuffering) [peerRead,peerWrite]
            raw <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
            expected <- right (Dictionary.parse raw)
            ended <- newEmptyMVar
            _ <- forkFinally (peer (BL.toStrict (Zlib.compress (BL.fromStrict raw))) peerRead peerWrite) (putMVar ended)
            observed <- Port.withHandles hostRead hostWrite $ do
                now <- Port.now
                capacity <- liftIO (right (Reliable.limits 1 128))
                seed <- liftIO (right (W.sequenceNumber 7))
                rate <- liftIO (right (Transmission.bitRate 250000))
                timing <- liftIO (right (RT.config RT.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000))))
                let scheduled = Link.start capacity seed rate timing now
                    (offered,_) = Link.run scheduled (Link.send now W.emptyPayload [] ())
                output <- liftIO (right offered >>= \case Link.Emit value -> pure value; other -> fail (show other))
                refused <- Port.submit output
                liftIO (check "handle transport refuses a scheduled-service output before writing" (refused == Left Port.RequiresScheduledService))
                connection <- liftIO (right (Connection.discoverBuffered capacity seed rate timing now (C.after (seconds 5) now)))
                dictionary <- drive connection
                liftIO (hPutStrLn stderr "handle transport: identified; leaving I/O scope")
                pure dictionary
            check "real pipe I/O identifies the same firmware dictionary" (observed == expected)
            takeMVar ended >>= either (fail . show) pure
    check "pipe transport test completes within its wall-clock bound" (finished == Just ())
    putStrLn "handle transport: real duplex pipes, unknown-sequence discovery, dictionary acquisition and timed-output rejection passed"

closePair :: (Handle,Handle) -> IO ()
closePair (a,b) = mapM_ (\handle -> do _ <- try @IOException (hClose handle); pure ()) [a,b]

drive :: Connection.Session link device () -> Port.Transport link Dictionary.Dictionary
drive state = do
    now <- Port.now
    let (serviced,next) = Connection.run state (Connection.service now Replay.Contiguous)
    decision <- liftIO (right serviced)
    case decision of
        Link.Emit output -> do
            submitted <- Port.submit output
            liftIO (right submitted)
            duplicate <- Port.submit output
            liftIO (check "one driver write stays owned until its completion is consumed" (duplicate == Left Port.WriteBusy))
        _ -> pure ()
    case Connection.dictionary next of
        Just dictionary | not (Connection.writePending next) && Connection.inFlight next == 0 -> pure dictionary
        _ -> do
            (at,event) <- Port.next (Connection.nextWake next)
            updated <- case event of
                Port.Input bytes -> do
                    let (result,received) = Connection.run next (Connection.receive at bytes)
                    _ <- liftIO (right result)
                    pure received
                Port.Submitted token -> do
                    let (result,completed) = Connection.run next (Connection.complete at token Link.Submitted)
                    _ <- liftIO (right result)
                    pure completed
                Port.Wake -> pure next
                other -> liftIO (fail ("unexpected transport event: " ++ show other))
            drive updated

peer :: B.ByteString -> Handle -> Handle -> IO ()
peer compressed input output = right (W.sequenceNumber 0) >>= loop Stream.empty
  where
    loop decoder expected = do
        bytes <- B.hGetSome input 4096
        unless (B.null bytes) $ do
            let (events,next) = Stream.feed bytes decoder
            frontier <- foldM respond expected [frame | Stream.Received _ frame <- events]
            loop next frontier
    respond expected frame = do
        let accepted = W.frameSequence frame == expected
            frontier = if accepted then W.nextSequence expected else expected
            body = W.payloadBytes (W.framePayload frame)
        reply <- if not accepted || B.null body then pure W.emptyPayload else do
            (Identify.Request offset count,rest) <- right (Identify.decodeRequest body)
            check "pipe peer receives exactly one identify command" (B.null rest)
            encoded <- right (Identify.encodeResponse (Identify.Response offset
                (B.take (fromIntegral count) (B.drop (fromIntegral offset) compressed))))
            right (W.payload encoded)
        -- Separate writes exercise the real stream reader without requiring
        -- the OS to preserve write boundaries as read boundaries.
        let encoded = W.encodeFrame (W.frame frontier reply)
        B.hPut output (B.take 2 encoded)
        B.hPut output (B.drop 2 encoded)
        hFlush output
        pure frontier
