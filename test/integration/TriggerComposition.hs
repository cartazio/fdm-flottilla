{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module TriggerComposition (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (seconds)
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Klipper.Trigger.Protocol qualified as P
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run now connection metadata = do
    dictionary <- maybe (fail "identified connection required") pure (Connection.dictionary connection)
    samples <- right (E.sampling 180 4 12000 False)
    timing <- right (P.schedule (C.tick 1200000) 360000 1200000)
    (start,initial) <- right (P.prepare (P.Plan (T.group 2) (P.OnEndstop (E.input 1) samples) (P.motor (S.objectId 0) :| []) timing)
        dictionary now (C.after (seconds 1) now) (C.after (seconds 60) now))
    -- Establish three batches using the same physical connection. Completion
    -- is tied to actual processed receipts, not to a call to the encoder.
    (t1,c1,p1) <- executeBatch now connection initial start metadata []
    (t2,c2,p2) <- batch t1 c1 p1 metadata []
    (t3,c3,monitoring) <- batch t2 c2 p2 metadata []
    let (offered,unchanged) = P.run monitoring (P.offer t3)
    check "monitoring occupies no publication lane" (offered == Right Nothing && P.result unchanged == Nothing)
    let ((),scheduled) = P.run monitoring (P.cancelAt (C.after (seconds (1/10)) t3) T.pastEndTime)
    owner <- right (Query.begin Q.Counter metadata t3 (C.after (seconds 5) t3) c3)
    let (issued,writing) = Query.run owner (Query.service t3 Replay.Contiguous)
    output <- right issued >>= emitted
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    check "another service can issue its query while trigger monitoring continues"
        (W.payloadBytes (W.framePayload frame) == B.pack [14])
    let at = C.after (seconds (1/100)) t3
        frontier = W.nextSequence (W.frameSequence frame)
        packet fields = W.encodeFrame . W.frame frontier <$> right (W.payload (wire fields))
    stopped <- packet [29,2,0,1,1600000]
    clock <- packet [15,1600100]
    let (received,answered) = Query.run writing (Query.receive at (stopped <> clock <> W.encodeFrame (W.frame frontier W.emptyPayload)))
    notices <- right received
    let protocol = foldl' (\state notice -> case notice of
            Connection.Unparsed bytes -> snd (P.run state (P.observe at bytes))
            _ -> state) scheduled notices
        (completed,settled) = Query.run answered (Query.complete at (Link.identifier output) Link.Submitted)
    _ <- right completed
    sample <- maybe (fail "independent clock query lost its result") pure (Query.result settled)
    check "query and trigger consume their own observations from the same read"
        (C.wireValue (Query.reading sample) == 1600100 && P.failure protocol == Nothing && P.result protocol == Nothing)
    check "an earlier hit removes the scheduled request from the next wakeup"
        (P.nextWake protocol == Just (C.after (seconds 60) now))
    released <- maybe (fail "clock query did not release") pure (Query.release settled)
    (_,_,finished) <- batch (C.after (seconds (2/100)) t3) released protocol metadata [[29,2,0,1,0]]
    check "trigger cleanup retains the hit reason after unrelated service traffic"
        (case P.result finished of Just report -> T.triggerReason report == T.endstopHit; _ -> False)

wire :: [Word32] -> B.ByteString
wire = B.concat . map (W.encodeWord32 W.NativeBits)
emitted :: Link.Decision link -> IO (Link.Output link)
emitted (Link.Emit output) = pure output
emitted other = fail (show other)

batch :: C.Instant C.Host -> Connection.Session link device a -> P.State event sensor device -> a -> [[Word32]]
    -> IO (C.Instant C.Host,Connection.Session link device a,P.State event sensor device)
batch now connection state metadata finalReports = do
    let (offered,waiting) = P.run state (P.offer now)
    work <- right offered >>= maybe (fail "expected trigger batch") pure
    executeBatch now connection waiting work metadata finalReports

executeBatch :: C.Instant C.Host -> Connection.Session link device a -> P.State event sensor device
    -> P.Batch event device -> a -> [[Word32]]
    -> IO (C.Instant C.Host,Connection.Session link device a,P.State event sensor device)
executeBatch now connection waiting work metadata finalReports = do
    (at,settled,observed) <- sendAll now connection waiting (P.payloads work)
    let (completed,next) = P.run observed (P.processed at (P.ticket work))
    _ <- right completed
    -- The receipt cannot advance a subsequent stage twice.
    let (duplicate,_) = P.run next (P.processed at (P.ticket work))
    check "a completed batch receipt cannot be reused" (case duplicate of Left _ -> True; _ -> False)
    let (following,otherBatch) = P.run next (P.offer at)
    case following of
        Right (Just _) -> do
            let (stale,_) = P.run otherBatch (P.processed at (P.ticket work))
            check "an old receipt cannot complete a newly offered batch" (case stale of Left _ -> True; _ -> False)
        _ -> pure ()
    pure (at,settled,next)
  where
    sendAll at current protocol [] = pure (at,current,protocol)
    sendAll at current protocol (body:rest) = do
        let (sent,writing) = Connection.run current (Connection.send at body [] metadata)
        output <- right sent >>= emitted
        (frame,_) <- right (W.decodeFrame (Link.bytes output))
        reports <- traverse (right . W.payload . wire) (if null rest then finalReports else [])
        let delivered = C.after (seconds (1/100)) at
            frontier = W.nextSequence (W.frameSequence frame)
            bytes = B.concat (map (W.encodeFrame . W.frame frontier) (reports ++ [W.emptyPayload]))
            (received,answered) = Connection.run writing (Connection.receive delivered bytes)
        notices <- right received
        check "batch command obtains a processed receipt"
            (length [() | Connection.LinkNotice (Link.NotificationReady _ _) <- notices] == 1)
        let observed = foldl' (\s notice -> case notice of
                Connection.Unparsed raw -> snd (P.run s (P.observe delivered raw)); _ -> s) protocol notices
            (callback,settled) = Connection.run answered (Connection.complete delivered (Link.identifier output) Link.Submitted)
        _ <- right callback
        sendAll (C.after (seconds (2/100)) at) settled observed rest
