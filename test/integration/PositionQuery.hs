-- Author: Carter Schonwald
module PositionQuery (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

data Motor
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: Dictionary.Dictionary -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run dictionary now connection metadata = do
    let query = Codec.StepperPosition (Command.objectId 1 :: Command.ObjectId Motor device)
        reply oid count = W.encodeInt32 W.NativeBits 17 <> W.encodeWord32 W.NativeBits oid
            <> W.encodeInt32 W.NativeBits count
        expires = C.after (seconds 5) now
    tags <- right (Codec.resolve query dictionary)
    check "position request includes its selected object"
        (Codec.encodeRequest tags == B.pack [16,1])
    mapM_ (\count -> do
        position <- right (Codec.decodeResponse tags (reply 1 count))
        check "position codec preserves signed wire extrema" (Codec.positionCount position == count))
        [minBound,-1,0,1,maxBound]
    check "position replies are routed by object"
        (Codec.decodeResponse tags (reply 2 7) == Left (Codec.UnexpectedObject 1 2))
    check "position framing rejects truncation, trailing data and out-of-domain objects"
        (isLeft (Codec.decodeResponse tags (B.pack [17,1]))
            && Codec.decodeResponse tags (reply 1 7 <> B.singleton 0) == Left (Codec.TrailingResponse (B.singleton 0))
            && Codec.decodeResponse tags (reply 256 7) == Left (Codec.InvalidObject 256))
    owner <- right (Query.begin query metadata now expires connection)
    let (issued,writing) = Query.run owner (Query.service now Replay.Contiguous)
    output <- right issued >>= \case Link.Emit value -> pure value; other -> fail (show other)
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    let at = C.after (seconds (1/100)) now
        frontier = W.nextSequence (W.frameSequence frame)
        incoming body state = do
            payload <- right (W.payload body)
            let (received,next) = Query.run state (Query.receive at (W.encodeFrame (W.frame frontier payload)))
            notices <- right received
            pure (notices,next)
    (unrelated,waiting) <- incoming (reply 2 7) writing
    check "another stepper's response remains visible but cannot answer this query"
        (Query.result waiting == Nothing && Query.failure waiting == Nothing
            && any (\case Connection.Unparsed bytes -> bytes == reply 2 7; _ -> False) unrelated)
    (_,answered) <- incoming (reply 1 (-7)) waiting
    check "position answer waits for the local write callback" (Query.result answered == Nothing)
    let (callback,settled) = Query.run answered (Query.complete at (Link.identifier output) Link.Submitted)
    _ <- right callback
    sample <- maybe (fail "position query has no sample") pure (Query.result settled)
    check "position sampling keeps its causal bracket and signed counter"
        (Query.issuedAt sample == now && Query.receivedAt sample == at
            && Codec.positionCount (Query.reading sample) == -7)
    (_,malformed) <- incoming (reply 256 7) writing
    check "an invalid object field is malformed, not unrelated traffic"
        (Query.failure malformed == Just (Query.Malformed (Codec.InvalidObject 256)))
