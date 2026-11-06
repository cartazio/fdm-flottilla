{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module ClockQuery (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Stream qualified as Stream

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: Dictionary.Dictionary -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run dictionary now connection metadata = do
    uptime <- right (Codec.resolve Codec.Uptime dictionary)
    counter <- right (Codec.resolve Codec.Counter dictionary)
    let encode = B.concat . map (W.encodeWord32 W.NativeBits)
    check "clock queries resolve their complete schemas" (Codec.encodeRequest uptime == encode [12] && Codec.encodeRequest counter == encode [14])
    check "uptime reconstruction does not overflow at uint64 maximum"
        (Codec.decodeResponse uptime (encode [13,maxBound,maxBound]) == Right (C.tick (2^(64::Int)-1)))
    check "counter reply stays a wrapped reading" (Codec.decodeResponse counter (encode [15,maxBound]) == Right (C.wireTick maxBound))
    check "clock response framing rejects suffix and truncation"
        (isLeft (Codec.decodeResponse uptime (encode [13,1]))
            && Codec.decodeResponse counter (encode [15,1,0]) == Left (Codec.TrailingResponse (encode [0])))
    let expires = C.after (seconds 5) now
    owner <- right (Query.begin Codec.Uptime metadata now expires connection)
    let (issued,writing) = Query.run owner (Query.service now Replay.Contiguous)
    output <- emitted issued
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    let at = C.after (seconds (1/100)) now
        body = encode [13,1,4294967280]
        receive sequence' bytes state = do
            payload <- right (W.payload bytes)
            let (received,next) = Query.run state (Query.receive at (W.encodeFrame (W.frame sequence' payload)))
            _ <- right received
            pure next
        accepted = W.nextSequence (W.frameSequence frame)
    old <- receive (W.frameSequence frame) body writing
    check "pre-acceptance clock response cannot answer the query" (Query.result old == Nothing)
    answered <- receive accepted body old
    check "clock answer waits for the local write callback" (Query.result answered == Nothing)
    let (completed,settled) = Query.run answered (Query.complete at (Link.identifier output) Link.Submitted)
    _ <- right completed
    sample <- maybe (fail "clock query has no sample") pure (Query.result settled)
    check "sample retains first issue and response times with the complete counter"
        (Query.issuedAt sample == now && Query.receivedAt sample == at && Query.reading sample == C.tick 8589934576)
    released <- maybe (fail "clock query did not release") pure (Query.release settled)
    check "clock query releases the same settled connection"
        (Connection.dictionary released == Just dictionary && Connection.inFlight released == 0 && not (Connection.writePending released))
    malformed <- receive accepted (body <> B.singleton 0) writing
    check "malformed response cannot publish a clock observation"
        (Query.failure malformed == Just (Query.Malformed (Codec.TrailingResponse (B.singleton 0))) && Query.result malformed == Nothing)
    let (firstCompletion,unanswered) = Query.run writing (Query.complete now (Link.identifier output) Link.Submitted)
    _ <- right firstCompletion
    wake <- maybe (fail "clock query has no replay wake") pure (Query.nextWake unanswered)
    let (offered,replaying) = Query.run unanswered (Query.service wake Replay.Contiguous)
    replay <- emitted offered
    let (replayEvents,_) = Stream.feed (Link.bytes replay) Stream.empty
    check "clock transport replay retains the original query frame"
        ([value | Stream.Received _ value <- replayEvents] == [frame])
    let later = C.after (seconds (1/100)) wake
        (replayCompletion,replayed) = Query.run replaying (Query.complete later (Link.identifier replay) Link.Submitted)
    _ <- right replayCompletion
    payload <- right (W.payload body)
    let (reply,recovered) = Query.run replayed (Query.receive later (W.encodeFrame (W.frame accepted payload)))
    _ <- right reply
    check "replay never moves the sample's lower time bound forward"
        (case Query.result recovered of Just sample' -> Query.issuedAt sample' == now && Query.receivedAt sample' == later; _ -> False)
    let (expired,stopped) = Query.run writing (Query.service expires Replay.Contiguous)
        (late,lateState) = Query.run stopped (Query.receive expires (W.encodeFrame (W.frame accepted payload)))
        (callback,drained) = Query.run lateState (Query.complete expires (Link.identifier output) Link.Submitted)
    check "clock query deadline expires at equality" (expired == Left (Query.Exchange (Query.Expired expires)))
    _ <- right late
    _ <- right callback
    check "late response and callback do not revive an expired sample"
        (Query.result drained == Nothing && case Query.release drained of Nothing -> True; _ -> False)
    let (boundaryCallback,boundaryState) = Query.run answered
            (Query.complete expires (Link.identifier output) Link.Submitted)
    _ <- right boundaryCallback
    check "the final callback at the deadline cannot retroactively complete a query"
        (Query.failure boundaryState == Just (Query.Expired expires) && Query.result boundaryState == Nothing)
    let (failedWrite,failed) = Query.run answered (Query.complete at (Link.identifier output) Link.Failed)
    _ <- right failedWrite
    check "a failed write invalidates an already received clock answer" (Query.failure failed == Just Query.WriteFailed && Query.result failed == Nothing)
  where
    emitted = (>>= \case Link.Emit value -> pure value; other -> fail (show other)) . right
