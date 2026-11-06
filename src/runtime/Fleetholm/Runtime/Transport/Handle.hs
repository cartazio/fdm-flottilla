{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE RankNTypes #-}
-- Buffered byte transport; no physical transmission-time attestation.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Transport.Handle
    ( Transport, withHandles, now, submit, next, Event (..), SubmitProblem (..) ) where

import Control.Concurrent (forkIOWithUnmask, killThread, newEmptyMVar, putMVar, takeMVar, rtsSupportsBoundThreads)
import Control.Concurrent.STM qualified as STM
import Control.Exception (IOException, finally, mask, onException, try)
import Control.Monad (unless)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Trans.Reader qualified as Reader
import Data.ByteString qualified as B
import Data.List (nub)
import Data.Ratio ((%))
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Link qualified as Link
import GHC.Clock (getMonotonicTimeNSec)
import System.IO

data Event link = Input !B.ByteString | Submitted !(Link.WriteId link)
    | WriteFailed !(Link.WriteId link) !IOException | ReadFailed !IOException | Closed | Wake
    deriving (Show)
data SubmitProblem = RequiresScheduledService | WriteBusy | TransportClosed deriving (Eq,Show)
data Port link = Port
    { events :: !(STM.TBQueue (Event link)), writes :: !(STM.TMVar (Link.Output link))
    , busy :: !(STM.TVar Bool), closed :: !(STM.TVar Bool) }
newtype Transport link a = Transport (Reader.ReaderT (Port link) IO a)
    deriving newtype (Functor,Applicative,Monad,MonadIO)

-- Takes exclusive ownership of both handles, configures binary unbuffered I/O,
-- and closes them on scope exit. The supplied shutdown must unblock pending
-- reads AND writes (e.g. socket shutdown or termination of an owned process).
-- Shutdown runs before worker cancellation; killThread alone cannot interrupt
-- every Handle backend's foreign I/O. It must be safe under exception masking.
-- The caller must discard protocol state on scope exit: cancellation can leave
-- a submitted write's outcome uncertain. Requires a threaded executable.
withHandles :: Handle -> Handle -> IO () -> (forall link. Transport link a) -> IO a
withHandles input output shutdown action = mask $ \restore -> do
    port <- (do
        unless rtsSupportsBoundThreads (ioError (userError "handle transport requires -threaded"))
        mapM_ (\handle -> hSetBinaryMode handle True >> hSetBuffering handle NoBuffering) handles
        Port <$> STM.newTBQueueIO 16 <*> STM.newEmptyTMVarIO <*> STM.newTVarIO False <*> STM.newTVarIO False)
        `onException` (shutdown `finally` close)
    readThread <- spawn (reader port)
        `onException` (shutdown `finally` close)
    writeThread <- spawn (writer port)
        `onException` (shutdown `finally` (stop readThread `finally` close))
    let cleanup = shutdown `finally` (stop writeThread `finally` (stop readThread `finally` close))
    (case action of Transport body -> restore (Reader.runReaderT body port)) `finally` cleanup
  where
    handles = nub [input,output]
    spawn work = do
        done <- newEmptyMVar
        thread <- forkIOWithUnmask (\unmask -> unmask work `finally` putMVar done ())
        pure (thread,done)
    stop (thread,done) = killThread thread >> takeMVar done
    close = mapM_ (\handle -> do _ <- try @IOException (hClose handle); pure ()) handles
    report port event = STM.atomically (STM.writeTBQueue (events port) event)
    terminal port event = STM.atomically $ do
        STM.writeTVar (closed port) True
        STM.writeTBQueue (events port) event
    reader port = do
        received <- try @IOException (B.hGetSome input 4096)
        case received of
            Left problem -> terminal port (ReadFailed problem)
            Right bytes | B.null bytes -> terminal port Closed
                        | otherwise -> report port (Input bytes) >> reader port
    writer port = do
        work <- STM.atomically (STM.takeTMVar (writes port))
        result <- try @IOException (B.hPut output (Link.bytes work) >> hFlush output)
        case result of
            Left problem -> terminal port (WriteFailed (Link.identifier work) problem)
            Right () -> report port (Submitted (Link.identifier work)) >> writer port

-- Monotone clock coordinates, in seconds. Rational conversion preserves the
-- observed nanosecond count; it does not assert nanosecond clock accuracy.
now :: Transport link (C.Instant C.Host)
now = liftIO monotonic
monotonic :: IO (C.Instant C.Host)
monotonic = C.hostTime . seconds . (% 1000000000) . toInteger <$> getMonotonicTimeNSec

-- Reserve one output until its completion event is consumed. A full OS write
-- plus hFlush attests submission only; it is not a UART drain or a device ACK.
submit :: Link.Output link -> Transport link (Either SubmitProblem ())
submit output
    | Link.serviceMode output /= Link.Buffered = pure (Left RequiresScheduledService)
    | otherwise = Transport $ Reader.ReaderT $ \port -> STM.atomically $ do
        stopped <- STM.readTVar (closed port)
        owned <- STM.readTVar (busy port)
        if stopped then pure (Left TransportClosed)
        else if owned then pure (Left WriteBusy)
        else do
            STM.writeTVar (busy port) True
            STM.putTMVar (writes port) output
            pure (Right ())

-- Timestamp events when delivered to the serial protocol owner. Worker enqueue
-- timestamps would not by themselves give a monotone cross-thread history.
-- Deadlines remain observable while an OS read/write is blocked. The loop
-- rounds waits upward, rechecks actual time, and bounds timer conversion.
next :: Maybe (C.Instant C.Host) -> Transport link (C.Instant C.Host,Event link)
next deadline = Transport $ Reader.ReaderT $ \port -> do
    event <- await port
    at <- monotonic
    pure (at,event)
  where
    takeEvent port = do
        event <- STM.readTBQueue (events port)
        case event of
            Submitted _ -> STM.writeTVar (busy port) False
            WriteFailed _ _ -> STM.writeTVar (busy port) False
            _ -> pure ()
        pure event
    await port = case deadline of
        Nothing -> STM.atomically (takeEvent port)
        Just expires -> do
            at <- monotonic
            if at >= expires then pure Wake else do
                let micros = min 1000000 (ceiling (1000000 * inSeconds (C.elapsed expires at)) :: Integer)
                timer <- STM.registerDelay (fromInteger micros)
                observed <- STM.atomically $ (Just <$> takeEvent port) `STM.orElse` do
                    STM.readTVar timer >>= STM.check
                    pure Nothing
                maybe (await port) pure observed
