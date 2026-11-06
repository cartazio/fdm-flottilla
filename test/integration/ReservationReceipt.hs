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
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Host.Klipper.MoveReservations qualified as Moves
import Fleetholm.Motion.Steps qualified as Steps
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
    (a,one) <- right (R.reserve (R.ByTime (C.tick 1)) empty)
    (b,two) <- right (R.reserve (R.ByTime (C.tick 1)) one)
    (c,three) <- right (R.reserve (R.ByTime (C.tick 1)) two)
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
    progressReceipts tags initial sequence1 sequence2 response

-- Controlled index observations exercise release/receipt ordering. These are
-- synthetic commanded indices, not physical measurements or query decoding.
-- Each compiled run is associated with its original reservation before sending;
-- the three run ordinals are preserved even when two commands share one frame.
progressReceipts :: Command.Tags Device -> Session -> W.Sequence -> W.Sequence -> W.Payload -> IO ()
progressReceipts tags initial sequence1 sequence2 response = do
    tolerance <- right (Compression.maxEarlyTicks 0)
    compiled <- right (Compression.compress Compression.LatestEnd tolerance (C.tick 0)
        [Pulse.request (C.tick at) direction () | (at,direction) <-
            [(10,Steps.Forward),(20,Steps.Forward),(30,Steps.Backward),(40,Steps.Backward),
             (50,Steps.Forward),(60,Steps.Forward)]])
        :: IO [Compression.Chunk Motor Device ()]
    empty <- right (R.start 3 (C.tick 0)) :: IO Ledger
    (x,y,z) <- case compiled of
        [x,y,z] -> pure (x,y,z)
        _ -> fail "progress receipt fixture must compile to three runs"
    (a,oneStream,one) <- right (Moves.reserve x (Moves.start (Steps.stepIndex 0)) empty)
    (b,twoStream,two) <- right (Moves.reserve y oneStream one)
    (c,progress,reserved) <- right (Moves.reserve z twoStream two)
    let encode chunk = B.concat (map (Command.encode W.NativeBits tags (Command.objectId 1 :: Command.ObjectId Motor Device))
            [Command.SetDirection (Compression.direction chunk),Command.QueueSteps (Compression.command chunk)])
    packed <- right (W.payload (encode x <> encode y))
    single <- right (W.payload (encode z))
    first <- send 0 packed [a,b] initial
    both <- send (1/100) single [c] first
    (none,ambiguous,samePool) <- right (Moves.observe (Steps.stepIndex 0) progress reserved)
    check "a repeated coordinate alone supplies no release credit" (null none && samePool == reserved)
    (_,accepted,unprocessed) <- receive (2/100) (W.frame sequence1 response) both reserved
    (early,peak,earlyRelease) <- right (Moves.observe (Steps.stepIndex 2) ambiguous unprocessed)
    check "release evidence before the dispatch frontier retains the notification obligation"
        (null early && R.available earlyRelease == 0)
    (prior,laterData,firstRetired) <- receive (3/100) (W.frame sequence2 response) accepted earlyRelease
    check "packed dispatch completion retires only the witnessed allocation"
        (prior == [a] && R.reservations firstRetired == [b,c])
    (secondRelease,returned,secondRetired) <- right (Moves.observe (Steps.stepIndex 0) peak firstRetired)
    check "release after processing returns the second slot" (secondRelease == [b])
    (ackRelease,acknowledged,awaitingLast) <- receive (4/100) (W.frame sequence2 W.emptyPayload) laterData secondRetired
    check "processing alone retains the last allocation" (null ackRelease && R.available awaitingLast == 2)
    (lastRelease,lastPeak,free) <- right (Moves.observe (Steps.stepIndex 2) returned awaitingLast)
    check "all three original allocations retire once" (lastRelease == [c] && R.available free == 3)
    (duplicate,_,unchanged) <- receive (5/100) (W.frame sequence2 W.emptyPayload) acknowledged free
    check "duplicate wire confirmation cannot credit a replacement slot" (null duplicate && unchanged == free)
    (repeated,sameStream,sameFree) <- right (Moves.observe (Steps.stepIndex 2) lastPeak free)
    check "repeated index observation never resubmits retired tickets"
        (null repeated && sameStream == lastPeak && sameFree == free)
    putStrLn "reservation progress: compiled reversals, run-to-ticket association, packed receipts and both release/processing orders passed"
    sharedPool

data OtherMotor

-- Distinct index origins share capacity without sharing their progress cursors.
sharedPool :: IO ()
sharedPool = do
    tolerance <- right (Compression.maxEarlyTicks 0)
    aRuns <- right (Compression.compress Compression.LatestEnd tolerance (C.tick 0)
        [Pulse.request (C.tick at) Steps.Forward () | at <- [10,20,40,60]])
        :: IO [Compression.Chunk Motor Device ()]
    bRuns <- right (Compression.compress Compression.LatestEnd tolerance (C.tick 0)
        [Pulse.request (C.tick at) Steps.Backward () | at <- [10,20]])
        :: IO [Compression.Chunk OtherMotor Device ()]
    (aFirst,aNext,bFirst) <- case (aRuns,bRuns) of
        ([x,y],[z]) -> pure (x,y,z)
        _ -> fail "shared pool fixture needs two A runs and one B run"
    empty <- right (R.start 2 (C.tick 0)) :: IO Ledger
    (a,aStream,one) <- right (Moves.reserve aFirst (Moves.start (Steps.stepIndex 0)) empty)
    (b,bStream,full) <- right (Moves.reserve bFirst (Moves.start (Steps.stepIndex 100)) one)
    check "a second motor cannot duplicate the shared pool's capacity"
        (Moves.reserve aNext aStream full == Left R.Full)
    (_,aProcessed) <- right (R.processed a full)
    (_,bothProcessed) <- right (R.processed b aProcessed)
    (aReleased,aEntered,oneFree) <- right (Moves.observe (Steps.stepIndex 1) aStream bothProcessed)
    check "A's first pulse releases A's record while B's stays reserved"
        (aReleased == [a] && R.reservations oneFree == [b])
    (nextTicket,aAppended,refilled) <- right (Moves.reserve aNext aEntered oneFree)
    (_,ready) <- right (R.processed nextTicket refilled)
    (noRelease,aEnd,stillFull) <- right (Moves.observe (Steps.stepIndex 2) aAppended ready)
    check "finishing the already entered run cannot free its successor"
        (null noRelease && stillFull == ready)
    (bReleased,_,bFree) <- right (Moves.observe (Steps.stepIndex 99) bStream stillFull)
    check "B's negative step from its own origin releases only B" (bReleased == [b])
    (nextReleased,_,free) <- right (Moves.observe (Steps.stepIndex 3) aEnd bFree)
    check "new A run returns the reused slot exactly once"
        (nextReleased == [nextTicket] && nextTicket /= a && R.available free == 2)
    check "unreachable observation preserves the caller's states"
        (case Moves.observe (Steps.stepIndex 99) aEnd bFree of Left (Moves.Progress _) -> True; _ -> False)
    -- A stale externally retired ticket halfway through a newly credited prefix
    -- must reject the entire transition, not return a partly advanced stream.
    emptyAgain <- right (R.start 2 (C.tick 0)) :: IO Ledger
    (firstTicket,firstStream,firstPool) <- right (Moves.reserve aFirst (Moves.start (Steps.stepIndex 0)) emptyAgain)
    (secondTicket,bothStream,bothPool) <- right (Moves.reserve aNext firstStream firstPool)
    (_,processedFirst) <- right (R.processed firstTicket bothPool)
    (_,processedBoth) <- right (R.processed secondTicket processedFirst)
    (_,stalePool) <- right (R.released secondTicket processedBoth)
    check "a failed multi-ticket observation is atomic"
        (Moves.observe (Steps.stepIndex 3) bothStream stalePool == Left (Moves.Reservation (R.Unknown secondTicket))
            && R.reservations stalePool == [firstTicket])
    putStrLn "move reservations: shared pool, distinct motor origins, partial-run refill, stale tickets and atomic rejection passed"
