{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Shutdown (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Maybe (isNothing)
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Query qualified as QueryCodec
import Fleetholm.Backend.Klipper.Shutdown qualified as Codec
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: Dictionary.Dictionary -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run dictionary now connection metadata = do
    tags <- right (Codec.resolve dictionary)
    let word = W.encodeWord32 W.NativeBits
        shutdown = B.singleton 18 <> word maxBound <> word 65535
        event = Codec.Shutdown maxBound 65535
        stopped = Connection.DeviceShutdown event
        at = C.after (seconds (1/100)) now
        expires = C.after (seconds 5) now
    check "shutdown preserves raw diagnostic clock and reason extrema"
        (Codec.decodeResponse tags shutdown == Right (Just event))
    check "already-shutdown report has no invented clock"
        (Codec.decodeResponse tags (B.pack [19,7]) == Right (Just (Codec.AlreadyShutdown 7)))
    check "shutdown codec leaves other response schemas alone"
        (Codec.decodeResponse tags (B.pack [13,0,7]) == Right Nothing)
    check "shutdown codec rejects truncated, trailing and oversized reason fields"
        (isLeft (Codec.decodeResponse tags (B.singleton 18))
            && isLeft (Codec.decodeResponse tags (shutdown <> B.singleton 0))
            && Codec.decodeResponse tags (B.singleton 19 <> word 65536) == Left (Codec.InvalidReason 65536))
    missing <- right (Dictionary.parse "{\"commands\":{},\"responses\":{}}")
    check "shutdown schemas must be present" (isLeft (Codec.resolve missing))
    body <- right (W.payload (B.singleton 14))
    let (offered,writing) = Connection.run connection (Connection.send now body [] metadata)
    output <- right offered >>= emitted
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    let frontier = W.nextSequence (W.frameSequence frame)
        packet bytes = W.encodeFrame . W.frame frontier <$> right (W.payload bytes)
    incoming <- packet shutdown
    let (received,failed) = Connection.run writing (Connection.receive at incoming)
    notices <- right received
    check "shutdown latches while acknowledgement and callback have distinct lifetimes"
        (Connection.failure failed == Just stopped && Connection.inFlight failed == 0
            && Connection.writePending failed && Connection.nextWake failed == Nothing
            && any (\case Connection.ShutdownReported value -> value == event; _ -> False) notices)
    let (sent,_) = Connection.run failed (Connection.send at body [] metadata)
        (serviced,_) = Connection.run failed (Connection.service at Replay.Contiguous)
        (completed,settled) = Connection.run failed (Connection.complete at (Link.identifier output) Link.Submitted)
    check "shutdown prohibits sends and replay" (sent == Left (Connection.Unavailable stopped)
        && serviced == Left (Connection.Unavailable stopped))
    _ <- right completed
    check "shutdown does not strand the outstanding callback" (not (Connection.writePending settled))
    repeated <- packet (B.pack [19,7])
    let (receivedAgain,stillFailed) = Connection.run settled (Connection.receive at repeated)
    laterNotices <- right receivedAgain
    check "later reports remain visible without replacing the first failure"
        (Connection.failure stillFailed == Just stopped
            && any (\case Connection.ShutdownReported (Codec.AlreadyShutdown 7) -> True; _ -> False) laterNotices
            && null [() | Connection.Failed _ <- laterNotices])
    malformed <- packet (B.singleton 18)
    let (_,bad) = Connection.run writing (Connection.receive at malformed)
    check "malformed response is not evidence of a shutdown"
        (case Connection.failure bad of Just (Connection.MalformedFirmware _) -> True; _ -> False)
    let (regressed,_) = Connection.run settled (Connection.receive now B.empty)
    check "failed connections still reject regressed host time" (isLeft regressed)
    -- Both frame orderings occur in a single read; neither may release a result.
    mapM_ (\shutdownFirst -> do
        owner <- right (Query.begin QueryCodec.Uptime metadata now expires connection)
        let (issued,pending) = Query.run owner (Query.service now Replay.Contiguous)
        request <- right issued >>= emitted
        (requestFrame,_) <- right (W.decodeFrame (Link.bytes request))
        let response bytes = W.encodeFrame . W.frame (W.nextSequence (W.frameSequence requestFrame))
                <$> right (W.payload bytes)
        answer <- response (B.pack [13,0,7])
        failureFrame <- response shutdown
        let batch = if shutdownFirst then failureFrame <> answer else answer <> failureFrame
            (observed,answered) = Query.run pending (Query.receive at batch)
        _ <- right observed
        let (callback,drained) = Query.run answered (Query.complete at (Link.identifier request) Link.Submitted)
        _ <- right callback
        check "query reply plus shutdown cannot succeed or release after callback settlement"
            (isNothing (Query.result drained) && isNothing (Query.release drained))
        let (twice,_) = Query.run drained (Query.complete at (Link.identifier request) Link.Submitted)
            (blocked,_) = Query.run drained (Query.service at Replay.Contiguous)
        check "query callback was settled exactly once" (isLeft twice)
        check "query reports the connection's shutdown"
            (blocked == Left (Query.Transport (Connection.Unavailable stopped)))) [False,True]
  where
    emitted (Link.Emit output) = pure output
    emitted other = fail (show other)
