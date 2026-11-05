-- Author: Carter Schonwald
module ReliableLaws (run) where

import Fleetholm.Runtime.Reliable qualified as R
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (foldM, forM_, unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Word (Word8)

data Link
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    limits <- right (R.limits 15 1024)
    forM_ [0..15] $ \initial -> forM_ [0..15] $ \count -> do
        sequence' <- right (W.sequenceNumber initial)
        payload <- right (W.payload (B.singleton 42))
        (_,state) <- foldM (\(entries,current) value -> do
            (entry,next) <- right (R.issue payload value current)
            pure (entries ++ [entry],next)) ([],R.start limits sequence' :: R.State Link Int) [0..count-1]
        forM_ [0..15] $ \received -> forM_ [False,True] $ \dataBearing -> do
            seqValue <- right (W.sequenceNumber received)
            body <- right (W.payload (if dataBearing then B.singleton 99 else B.empty))
            let frame = W.frame seqValue body
                delta = (fromIntegral received-fromIntegral initial) `mod` (16::Int)
                result = R.receive frame state
            if delta > count then check "acknowledgement outside sent window rejected" (isLeft result)
            else do
                (receipt,next) <- right result
                let ready = if dataBearing then max 0 (delta-1) else delta
                check "accepted prefix and notification prefix remain distinct"
                    (map R.value (R.accepted receipt) == [0..delta-1] && map R.value (R.notificationReady receipt) == [0..ready-1])
                check "only unaccepted frames remain replayable" (map R.value (R.pending next) == [delta..count-1])
                check "accepted metadata retained until notification eligibility"
                    (map R.value (R.awaitingNotification next) == [ready..delta-1])
                check "byte reservations include pending notification frame"
                    (R.reservedBytes next == (count-ready)*6)
                check "response payload preserved independently of host frontier"
                    (R.response receipt == if dataBearing then Just body else Nothing)
                (again,same) <- right (R.receive frame next)
                check "repeated frontier does not accept or notify twice"
                    (null (R.accepted again) && null (R.notificationReady again))
                check "repeat data remains observable" (R.response again == R.response receipt)
                check "duplicate input preserves pending payloads" (R.pending same == R.pending next)
    boundaries
    simulate
    sequenceReuse
    putStrLn "reliable: 8192 sequence/frontier cases; duplicate-response preservation, byte credit, notification lag, 300-frame loss/replay simulation and stale-alias witness passed"

boundaries :: IO ()
boundaries = do
    check "full modulo window rejected" (isLeft (R.limits 16 1024))
    check "impossible byte capacity rejected" (isLeft (R.limits 1 4))
    limits <- right (R.limits 2 12)
    sequence' <- right (W.sequenceNumber 15)
    body <- right (W.payload (B.singleton 1))
    let empty = R.start limits sequence' :: R.State Link Int
    (a,one) <- right (R.issue body 10 empty)
    (b,two) <- right (R.issue body 11 one)
    check "full send window is explicit" (isLeft (R.issue body 12 two))
    check "sequence wraps without changing local identity"
        (map (W.sequenceValue . W.frameSequence . R.frame) [a,b] == [15,0]
            && map (R.ticketNumber . R.ticket) [a,b] == [15,16])
    check "replay bytes retain original framing"
        (R.replayBytes two == Just (B.singleton 126 <> W.encodeFrame (R.frame a) <> W.encodeFrame (R.frame b)))
    seqOne <- right (W.sequenceNumber 1)
    dataBody <- right (W.payload (B.singleton 99))
    (_,seen) <- right (R.receive (W.frame seqOne dataBody) two)
    check "data frontier removes retry obligation but retains last notification" (null (R.pending seen) && R.reservedBytes seen == 6)
    (_,more) <- right (R.issue body 12 seen)
    check "notification credit constrains further issue" (isLeft (R.issue body 13 more))
    ackBody <- right (W.payload B.empty)
    (firstAck,confirmed) <- right (R.receive (W.frame seqOne ackBody) more)
    check "pure ack releases data-delayed notification" (map R.value (R.notificationReady firstAck) == [11] && R.reservedBytes confirmed == 6)
    (duplicate,_) <- right (R.receive (W.frame seqOne ackBody) confirmed)
    check "duplicate empty acknowledgement reports a retry hint" (R.retrySuggested duplicate)
    check "empty replay emits no synchronization byte" (R.replayBytes empty == Nothing)

-- Independent peer model accepts the next wire sequence only. Each round drops
-- the first transmission of one frame, delivers the suffix out of order, then
-- replays the exact pending bytes. Some successful acknowledgements are lost,
-- causing a whole replay of frames the peer has already accepted.
simulate :: IO ()
simulate = do
    limits <- right (R.limits 12 768)
    sequence' <- right (W.sequenceNumber 0)
    final <- foldM roundTrip (0::Int,[],[],R.start limits sequence' :: R.State Link Int) [0..24]
    let (peer,accepted,notified,state) = final
    check "peer accepts every command exactly once across sequence wraps" (peer == 300 && accepted == [0..299])
    check "notification completion occurs once per issued frame" (notified == [0..299])
    check "fully acknowledged link has no retained bytes" (R.reservedBytes state == 0 && null (R.pending state))
  where
    roundTrip (peer,accepted,notified,state) roundNumber = do
        (entries,sent) <- foldM (\(out,current) value -> do
            body <- right (W.payload (B.pack [fromIntegral (value `div` 256),fromIntegral value]))
            (entry,next) <- right (R.issue body value current)
            pure (out ++ [entry],next)) ([],state) [roundNumber*12..roundNumber*12+11]
        let lost = roundNumber `mod` 12
            firstAttempt = take lost entries ++ drop (lost+1) entries
        (partial,seen) <- foldM peerReceive (peer,accepted) firstAttempt
        (complete,received) <- foldM peerReceive (partial,seen) (R.pending sent)
        check "replay fills dropped prefix gap" (complete == peer+12)
        -- Lost ACK: retransmit accepted frames, which the peer must discard.
        (unchanged,same) <- foldM peerReceive (complete,received) (R.pending sent)
        check "lost-ACK replay does not re-execute payloads" (unchanged == complete && same == received)
        seqValue <- right (W.sequenceNumber (fromIntegral (complete `mod` 16) :: Word8))
        dataBody <- right (W.payload (B.singleton 7))
        (dataReceipt,observed) <- right (R.receive (W.frame seqValue dataBody) sent)
        ackBody <- right (W.payload B.empty)
        (ackReceipt,next) <- right (R.receive (W.frame seqValue ackBody) observed)
        pure (complete,received,notified ++ map R.value (R.notificationReady dataReceipt ++ R.notificationReady ackReceipt),next)
    peerReceive (expected,values) entry = do
        let bytes = R.encoded entry
        check "retained bytes agree with the issued frame" (bytes == W.encodeFrame (R.frame entry))
        (decoded,rest) <- right (W.decodeFrame bytes)
        check "peer receives a complete unchanged frame" (B.null rest && decoded == R.frame entry)
        let actual = fromIntegral (W.sequenceValue (W.frameSequence decoded))
        if actual == expected `mod` 16 then do
            let payload = B.unpack (W.payloadBytes (W.framePayload decoded))
            value <- case payload of [hi,lo] -> pure (fromIntegral hi*256+fromIntegral lo); _ -> fail "peer payload malformed"
            check "wire payload identifies the expected absolute command" (value == expected)
            pure (expected+1,values ++ [value])
        else pure (expected,values)

-- A counterexample to claiming freshness from four sequence bits. Both the
-- old and current ACK are valid frames with identical bytes. The live adapter
-- must establish the ordered/fresh stream contract; local tickets do not do so.
sequenceReuse :: IO ()
sequenceReuse = do
    limits <- right (R.limits 1 64)
    sequence' <- right (W.sequenceNumber 0)
    body <- right (W.payload (B.singleton 1))
    ackBody <- right (W.payload B.empty)
    let initial = R.start limits sequence' :: R.State Link Int
    reused <- foldM (\state n -> do
        (_,sent) <- right (R.issue body n state)
        seqValue <- right (W.sequenceNumber (fromIntegral ((n+1) `mod` 16)))
        (_,next) <- right (R.receive (W.frame seqValue ackBody) sent)
        pure next) initial [0..15]
    (_,sent) <- right (R.issue body 16 reused)
    seqOne <- right (W.sequenceNumber 1)
    (receipt,_) <- right (R.receive (W.frame seqOne ackBody) sent)
    check "old sequence-one ACK aliases current acknowledgement after reuse"
        (map (R.ticketNumber . R.ticket) (R.accepted receipt) == [16])
