-- Author: Carter Schonwald
module IdentifyExchange (run) where

import Control.Monad (unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.Identify qualified as Codec
import Fleetholm.Clock qualified as Clock
import Fleetholm.Mechanics
import Fleetholm.Runtime.Identify.Exchange qualified as E

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> Clock.Instant Clock.Host
host = Clock.hostTime . seconds

offer :: Rational -> E.Exchange -> IO (E.Attempt,Codec.Request)
offer time state = right (E.request (host time) state) >>= maybe (fail "expected identify offer") pure

run :: IO ()
run = do
    (first,body) <- offer 0 E.start
    check "first identify request" (body == Codec.Request 0 40)
    check "inspection does not consume an identify offer" (E.request (host 0) E.start == Right (Just (first,body)))
    sent <- right (E.submitted (host 0) first E.start)
    check "link replay owns the entire unacknowledged interval"
        (E.nextWake sent == Nothing && E.request (host 100) sent == Right Nothing)
    check "an offered request is committed only once" (E.submitted (host 0) first sent == Left E.StaleAttempt)
    let acked = E.acknowledge (host 1) first sent
    check "first response grace begins at acknowledgement" (E.nextWake acked == Just (host (101/100)))
    check "early wake does not retry" (E.request (host (1009/1000)) acked == Right Nothing)
    check "duplicate acknowledgement cannot postpone retry" (E.acknowledge (host 2) first acked == acked)
    (second,_) <- offer (101/100) acked
    check "fresh retry has distinct identity" (first /= second)
    beforeRetry <- right (E.receive (Codec.Response 0 (B.replicate 7 0)) acked)
    check "progress invalidates an offered but unsubmitted retry"
        (E.submitted (host (101/100)) second beforeRetry == Left E.StaleAttempt)
    retried <- right (E.submitted (host (101/100)) second acked)
    check "late acknowledgement cannot arm the next attempt" (E.acknowledge (host 2) first retried == retried)
    progressed <- right (E.receive (Codec.Response 0 (B.replicate 7 0)) retried)
    check "response progress removes old wake" (E.nextWake progressed == Nothing)
    check "old acknowledgement cannot affect next offset" (E.acknowledge (host 2) second progressed == progressed)
    (third,nextBody) <- offer 2 progressed
    check "progress advances offset and invalidates old offer" (third /= second && nextBody == Codec.Request 7 40)
    check "stale submission cannot claim next offset" (E.submitted (host 2) second progressed == Left E.StaleAttempt)
    nextSent <- right (E.submitted (host 2) third progressed)
    check "progress resets response grace" (E.nextWake (E.acknowledge (host 3) third nextSent) == Just (host (301/100)))
    mismatched <- right (E.receive (Codec.Response 0 (B.replicate 7 0)) nextSent)
    check "duplicate response does not reset attempt state" (mismatched == nextSent)
    exhausted <- retries 0 [10,20,40,80,160] E.start
    check "six acknowledged unanswered attempts exhaust the exchange"
        (E.request (host 1) exhausted == Left E.ResponseTimeout)
    putStrLn "identify exchange: ACK ownership, retry schedule, stale attempts and progress invalidation passed"
  where
    retries time delays state = do
        (token,_) <- offer time state
        sent <- right (E.submitted (host time) token state)
        let acked = E.acknowledge (host time) token sent
        case delays of
            [] -> do
                check "final ACK permits immediate exhaustion" (E.nextWake acked == Just (host time))
                pure acked
            delay:rest -> do
                let next = time + delay/1000
                check "response backoff follows selected schedule" (E.nextWake acked == Just (host next))
                retries next rest acked
