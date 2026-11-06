-- Lifecycle checks against the actual configuration owner and connection.
-- Author: Carter Schonwald
module ConfigureChecks (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as Clock
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

type Owner connection device = Configure.Session connection device String

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: Dictionary.Dictionary -> Clock.Instant Clock.Host
    -> Connection.Session connection device (Either Configure.Attempt String) -> IO ()
run dictionary now connection = do
    tags <- right (Config.resolve dictionary)
    let token = Config.identity 0x12345678
        wrong = Config.identity 7
        ready = Config.Status True token False 64
        plan = Configure.Plan token [] [] [] 4
        begin policy = right (Configure.begin plan policy now (Clock.after (seconds 5) now) connection)
    forM_ [(Configure.RequireUnconfigured,ready,Configure.AlreadyConfigured ready)
          ,(Configure.AttachMatching,Config.Status True wrong False 64,Configure.IdentityMismatch token wrong)
          ,(Configure.AttachMatching,Config.Status False token True 0,Configure.Shutdown)] $ \(policy,status,expected) -> do
        owner <- begin policy
        (failed,at) <- answer tags (Just status) now owner
        failedWith expected at failed
    -- Empty command lists isolate final-status validation from code generation.
    forM_ [(Config.Status False token False 0,Configure.NotConfigured)
          ,(Config.Status True wrong False 64,Configure.IdentityMismatch token wrong)
          ,(Config.Status True token False 3,Configure.InsufficientMoves 4 3)] $ \(status,expected) -> do
        owner <- begin Configure.AttachMatching
        (verifying,at) <- answer tags (Just ready) now owner
        (failed,end) <- answer tags (Just status) at verifying
        failedWith expected end failed
    owner <- begin Configure.AttachMatching
    (verifying,verifiedAt) <- answer tags (Just ready) now owner
    (finalOutput,finalWriting) <- issue verifiedAt verifying
    finalStatus <- right (W.payload (Config.encodeStatus tags ready))
    shutdown <- right (W.payload (B.pack [19,7]))
    let shutdownAt = Clock.after (seconds (1/1000)) (Link.finishes finalOutput)
    finalAnswered <- deliver shutdownAt finalStatus finalOutput finalWriting
    check "configuration status can finish while its local callback is outstanding"
        (Configure.result finalAnswered /= Nothing)
    finalStopped <- deliver shutdownAt shutdown finalOutput finalAnswered
    finalDrained <- complete shutdownAt finalOutput finalStopped
    check "shutdown revokes configuration success and still settles its callback"
        (Configure.result finalDrained == Nothing && Configure.nextWake finalDrained == Nothing
            && case Configure.release finalDrained of Nothing -> True; _ -> False)
    let (blockedByShutdown,_) = Configure.run finalDrained (Configure.service shutdownAt Replay.Contiguous)
    check "configuration service exposes the connection failure"
        (case blockedByShutdown of Left (Configure.Transport (Connection.Unavailable (Connection.DeviceShutdown _))) -> True; _ -> False)
    forM_ [(now,owner),(verifiedAt,verifying)] $ \(queryAt,queryOwner) -> do
        (queryOutput,queryWriting) <- issue queryAt queryOwner
        queryDone <- complete (Link.finishes queryOutput) queryOutput queryWriting
        malformedBody <- right (W.payload (Config.encodeStatus tags ready <> B.singleton 10))
        rejected <- deliver (Link.finishes queryOutput) malformedBody queryOutput queryDone
        check "trailing status bytes cannot advance inspection or publish final configuration"
            (Configure.failure rejected /= Nothing && Configure.result rejected == Nothing
                && case Configure.release rejected of Nothing -> True; _ -> False)
    (exhausted,at) <- attempts tags Nothing 6 now owner
    failedWithAfterService Configure.ResponseTimeout at exhausted
    (lastResponse,end) <- attempts tags (Just ready) 6 now owner
    (established,doneAt) <- answer tags (Just ready) end lastResponse
    check "last-attempt ACK and response together do not exhaust the query"
        (Configure.result established == Just (Configure.Established Configure.Attached ready 60))
    let (later,retained) = Configure.run established (Configure.service (Clock.after (seconds 10) doneAt) Replay.Contiguous)
    check "successful configuration has no residual transaction deadline"
        (later == Right Link.NoOutput && Configure.result retained == Configure.result established && Configure.nextWake retained == Nothing)
    lateResponse tags ready now owner
    let deadline = Clock.after (seconds (1/10)) now
    expiring <- right (Configure.begin plan Configure.AttachMatching now deadline connection)
    (output,writing) <- issue now expiring
    check "whole-transaction deadline remains observable during an outstanding driver write"
        (Configure.nextWake writing == Just deadline)
    let (expired,stopped) = Configure.run writing (Configure.service deadline Replay.Contiguous)
    check "expiry occurs at the exact boundary before emitting more work"
        (expired == Left (Configure.Configuration (Configure.Expired deadline)))
    body <- right (W.payload (Config.encodeStatus tags ready))
    observed <- deliver deadline body output stopped
    check "late status cannot complete an expired transaction" (Configure.result observed == Nothing)
    completed <- complete deadline output observed
    failedWith (Configure.Expired deadline) deadline completed
    let (regressed,unchanged) = Configure.run completed (Configure.service now Replay.Contiguous)
    check "clock regression still reaches the shared time owner after expiry"
        (case regressed of Left (Configure.Transport _) -> Configure.failure unchanged == Configure.failure completed; _ -> False)

failedWith :: Configure.Failure -> Clock.Instant Clock.Host -> Owner connection device -> IO ()
failedWith expected now owner = do
    check "configuration failure is retained without releasing the connection"
        (Configure.failure owner == Just expected && Configure.result owner == Nothing
            && Configure.nextWake owner == Nothing && case Configure.release owner of Nothing -> True; _ -> False)
    let (serviced,_) = Configure.run owner (Configure.service now Replay.Contiguous)
    check "failed configuration emits no fresh commands" (serviced == Left (Configure.Configuration expected))

failedWithAfterService :: Configure.Failure -> Clock.Instant Clock.Host -> Owner connection device -> IO ()
failedWithAfterService expected now owner = do
    let (_,failed) = Configure.run owner (Configure.service now Replay.Contiguous)
    failedWith expected now failed

-- Six original queries, each acknowledged. Only the final one may have a
-- response; link retransmission is not counted as a fresh query attempt.
attempts :: Config.Tags device -> Maybe Config.Status -> Int -> Clock.Instant Clock.Host
    -> Owner connection device -> IO (Owner connection device,Clock.Instant Clock.Host)
attempts tags final remaining now owner = do
    (next,at) <- answer tags (if remaining == 1 then final else Nothing) now owner
    if remaining == 1 then pure (next,at) else do
        wake <- maybe (fail "ACK-only query has no response deadline") pure (Configure.nextWake next)
        check "response retry waits after acknowledgement" (wake > at)
        attempts tags final (remaining-1) wake next

lateResponse :: Config.Tags device -> Config.Status -> Clock.Instant Clock.Host -> Owner connection device -> IO ()
lateResponse tags status now owner = do
    (original,writing) <- issue now owner
    completed <- complete (Link.finishes original) original writing
    let at = Clock.after (seconds (1/1000)) (Link.finishes original)
    acknowledged <- deliver at W.emptyPayload original completed
    wake <- maybe (fail "query has no retry deadline") pure (Configure.nextWake acknowledged)
    (retry,retrying) <- issue wake acknowledged
    body <- right (W.payload (Config.encodeStatus tags status))
    -- This response acknowledges only the first query. It is semantically
    -- useful, but cannot settle the newer query's write or link credit.
    progressed <- deliver (Link.finishes retry) body original retrying
    let (blocked,_) = Configure.run progressed (Configure.service (Link.finishes retry) Replay.Contiguous)
    check "late useful status does not steal the retry's driver callback" (blocked == Right Link.AwaitCompletion)
    finished <- complete (Link.finishes retry) retry progressed
    let (waiting,_) = Configure.run finished (Configure.service (Link.finishes retry) Replay.Contiguous)
    check "late useful status does not release retry credit" (waiting == Right Link.NoOutput)
    accepted <- deliver (Link.finishes retry) W.emptyPayload retry finished
    (established,_) <- answer tags (Just status) (Link.finishes retry) accepted
    check "late status advances once outstanding retry ownership is settled"
        (Configure.result established == Just (Configure.Established Configure.Attached status 60))

issue :: Clock.Instant Clock.Host -> Owner connection device -> IO (Link.Output connection,Owner connection device)
issue now owner = do
    let (serviced,next) = Configure.run owner (Configure.service now Replay.Contiguous)
    output <- right serviced >>= \case
        Link.Emit value -> pure value
        other -> fail ("expected query output: " ++ show other)
    (frame,suffix) <- right (W.decodeFrame (Link.bytes output))
    check "query checks issue only get_config originals"
        (B.null suffix && W.payloadBytes (W.framePayload frame) == B.singleton 2)
    pure (output,next)

complete :: Clock.Instant Clock.Host -> Link.Output connection -> Owner connection device -> IO (Owner connection device)
complete now output owner = do
    let (result,next) = Configure.run owner (Configure.complete now (Link.identifier output) Link.Written)
    _ <- right result
    pure next

deliver :: Clock.Instant Clock.Host -> W.Payload -> Link.Output connection -> Owner connection device -> IO (Owner connection device)
deliver now body output owner = do
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    let reply = W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) body)
        (received,next) = Configure.run owner (Configure.receive now reply)
    _ <- right received
    pure next

answer :: Config.Tags device -> Maybe Config.Status -> Clock.Instant Clock.Host -> Owner connection device
    -> IO (Owner connection device,Clock.Instant Clock.Host)
answer tags response now owner = do
    (output,writing) <- issue now owner
    completed <- complete (Link.finishes output) output writing
    body <- maybe (pure W.emptyPayload) (right . W.payload . Config.encodeStatus tags) response
    let at = Clock.after (seconds (1/1000)) (Link.finishes output)
    next <- deliver at body output completed
    pure (next,at)
