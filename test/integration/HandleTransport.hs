-- Author: Carter Schonwald
{-# LANGUAGE RankNTypes #-}
module HandleTransport (run, peerMain) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (foldM, forever, unless, when)
import Control.Monad.IO.Class (liftIO)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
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
import System.Environment (getExecutablePath)
import System.Process (CreateProcess (..), StdStream (..), proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import GHC.IO.SubSystem (isWindowsNativeIO)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    finished <- timeout 10000000 $ do
            raw <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
            expected <- right (Dictionary.parse raw)
            observed <- withPeer "identify" $ do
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
                drive connection
            check "real pipe I/O identifies the same firmware dictionary" (observed == expected)
            withPeer "idle" $ do
                start <- Port.now
                let deadline = C.after (seconds (1/100)) start
                (at,event) <- Port.next (Just deadline)
                liftIO (check "deadline wakes while the pipe reader is blocked"
                    (at >= deadline && case event of Port.Wake -> True; _ -> False))
            withPeer "closed" $ do
                (_,event) <- Port.next Nothing
                liftIO (check "EOF is an event, not a successful response" (case event of Port.Closed -> True; _ -> False))
            withPeer "no-input" $ do
                (_,ready) <- Port.next Nothing
                liftIO (check "peer closed its input before the write attempt"
                    (case ready of Port.Input bytes -> bytes == B.singleton 1; _ -> False))
                (output,writing) <- bufferedOutput
                Port.submit output >>= liftIO . right
                (at,event) <- Port.next Nothing
                case event of
                    Port.WriteFailed token _ -> do
                        let (result,failed) = Link.run writing (Link.complete at token Link.Failed)
                        liftIO (right result)
                        liftIO (check "failed OS write retains the unaccepted command for explicit recovery"
                            (token == Link.identifier output && length (Link.pending failed) == 1 && Link.activeOutput failed == Nothing))
                    other -> liftIO (fail ("expected write failure, got " ++ show other))
                rejected <- Port.submit output
                liftIO (check "failed handle transport refuses subsequent writes" (rejected == Left Port.TransportClosed))
            exceptional <- try @IOException (withPeer "idle" (liftIO (ioError (userError "caller failure"))) :: IO ())
            check "caller exceptions leave the I/O scope without hanging" (isLeft exceptional)
    check "pipe transport test completes within its wall-clock bound" (finished == Just ())
    putStrLn "handle transport: subprocess pipes, discovery, dictionary acquisition, timed-output rejection, idle deadlines, EOF, write failure and exceptional shutdown passed"

data Device
bufferedOutput :: Port.Transport link (Link.Output link,Link.Session link Device ())
bufferedOutput = do
    now <- Port.now
    capacity <- liftIO (right (Reliable.limits 1 128))
    sequence' <- liftIO (right (W.sequenceNumber 0))
    rate <- liftIO (right (Transmission.bitRate 250000))
    timing <- liftIO (right (RT.config RT.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000))))
    let initial = Link.startBuffered capacity sequence' rate timing now
        (offered,writing) = Link.run initial (Link.send now W.emptyPayload [] ())
    output <- liftIO (right offered >>= \case Link.Emit value -> pure value; other -> fail (show other))
    pure (output,writing)

withPeer :: String -> (forall link. Port.Transport link a) -> IO a
withPeer mode action = do
    when isWindowsNativeIO (fail "subprocess transport fixture requires --io-manager=mio; WinIO shutdown remains unresolved")
    executable <- getExecutablePath
    withCreateProcess (proc executable ["--transport-peer",mode]) {std_in=CreatePipe,std_out=CreatePipe} $ \input output _ process ->
        case (input,output) of
            (Just hostWrite,Just hostRead) -> do
                value <- Port.withHandles hostRead hostWrite (terminateProcess process) action
                _ <- waitForProcess process
                pure value
            _ -> fail "subprocess pipes were not created"

peerMain :: String -> IO ()
peerMain mode = do
    mapM_ (\handle -> hSetBinaryMode handle True >> hSetBuffering handle NoBuffering) [stdin,stdout]
    case mode of
        "identify" -> do
            raw <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
            peer (BL.toStrict (Zlib.compress (BL.fromStrict raw))) stdin stdout
        "idle" -> forever (threadDelay 1000000)
        "closed" -> hClose stdout >> forever (threadDelay 1000000)
        "no-input" -> do
            hClose stdin
            B.hPut stdout (B.singleton 1)
            hFlush stdout
            forever (threadDelay 1000000)
        _ -> fail "unknown transport peer mode"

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
