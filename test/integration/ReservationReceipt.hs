-- Wire receipt frontiers connected to resource-processing evidence.
-- Author: Carter Schonwald
module ReservationReceipt (run) where

import Control.Monad (foldM, unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Runtime.Klipper.Reservation qualified as Receipt
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Reservation qualified as R
import Fleetholm.Runtime.RoundTrip qualified as RoundTrip
import Fleetholm.Runtime.Transmission qualified as Transmission

data Device
data Pool
data Wire
data Motor
type Ledger = R.State Pool Device
type Session = Link.Session Wire Device [R.Ticket Pool]
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds

send :: Rational -> W.Payload -> [R.Ticket Pool] -> Session -> IO Session
send at body metadata link = do
    let (result,writing) = Link.run link (Link.send (host at) body [] metadata)
    output <- right result >>= \case Link.Emit value -> pure value; other -> fail (show other)
    let (completed,next) = Link.run writing (Link.complete (host at) (Link.identifier output) Link.Submitted)
    _ <- right completed
    pure next

receive :: Rational -> W.Frame -> Session -> Ledger -> IO ([R.Ticket Pool],Session,Ledger)
receive at frame link state = do
    let bytes = W.encodeFrame frame
        (prefix,partial) = Link.run link (Link.receive (host at) (B.take 2 bytes))
        (suffix,next) = Link.run partial (Link.receive (host at) (B.drop 2 bytes))
    first <- right prefix
    rest <- right suffix
    (retired,updated) <- right (foldM (\(released,current) notice -> do
        (more,changed) <- Receipt.observe id notice current
        pure (released ++ more,changed)) ([],state) (first ++ rest))
    pure (retired,next,updated)

run :: IO ()
run = do
    empty <- right (R.start 3 (C.tick 0)) :: IO Ledger
    (a,one) <- right (R.reserve (C.tick 1) empty)
    (b,two) <- right (R.reserve (C.tick 1) one)
    (c,three) <- right (R.reserve (C.tick 1) two)
    (_,ready) <- right (R.advance (C.tick 10) three)
    capacity <- right (Reliable.limits 2 128)
    sequence0 <- right (W.sequenceNumber 0)
    sequence1 <- right (W.sequenceNumber 1)
    sequence2 <- right (W.sequenceNumber 2)
    rate <- right (Transmission.bitRate 250000)
    timing <- right (RoundTrip.config RoundTrip.MeasuredFirst (seconds (1/40)) (seconds 5) (seconds (1/1000)))
    tags <- right (Command.tags (Command.tag (-32)) (Command.tag 42) (Command.tag 320))
    progression <- right (Compression.run 10 1 0)
    let encoded = Command.encode W.NativeBits tags (Command.objectId 1 :: Command.ObjectId Motor Device)
            (Command.QueueSteps progression)
        initial = Link.startBuffered capacity sequence0 rate timing (host 0)
    packed <- right (W.payload (encoded <> encoded))
    single <- right (W.payload encoded)
    first <- send 0 packed [a,b] initial
    both <- send (1/100) single [c] first
    response <- right (W.payload (B.singleton 15))
    (premature,dataAccepted,stillReserved) <- receive (2/100) (W.frame sequence1 response) both ready
    check "data acceptance cannot confirm even already-due resource releases"
        (null premature && R.available stillReserved == 0)
    (previous,laterData,lastReserved) <- receive (3/100) (W.frame sequence2 response) dataAccepted stillReserved
    check "a later dispatch confirms every allocation in the prior packed frame only"
        (previous == [a,b] && R.available lastReserved == 2 && R.reservations lastReserved == [c])
    (lastRelease,acknowledged,free) <- receive (4/100) (W.frame sequence2 W.emptyPayload) laterData lastReserved
    check "empty acknowledgement confirms the current frame's processing"
        (lastRelease == [c] && R.available free == 3)
    (duplicate,_,unchanged) <- receive (5/100) (W.frame sequence2 W.emptyPayload) acknowledged free
    check "duplicate acknowledgement cannot repeat resource retirement" (null duplicate && unchanged == free)
    putStrLn "reservation receipts: packed commands, data acceptance/processing frontiers, fragmented frames and duplicate ACKs passed"
