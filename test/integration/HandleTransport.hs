-- Author: Carter Schonwald
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}
module HandleTransport (run, peerMain) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (foldM, forM_, forever, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict qualified as State
import ConfigurationStartup qualified as ConfigurationPeer
import Acquisition qualified
import ClockQuery qualified
import PositionQuery qualified
import PositionReconciliation qualified
import Shutdown qualified
import Endstop qualified
import TriggerOwner qualified
import TriggerComposition qualified
import PublicationOwner qualified
import MoveStreaming qualified
import BufferedMotion qualified
import Firmware qualified
import TriggerTimerChecks qualified
import TriggerTimers qualified as Timers
import FixtureClock qualified
import UARTExchange qualified as UARTPeer
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as BL
import Data.Either (isLeft)
import Data.Foldable (toList)
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.Int (Int32)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict qualified as Map
import Data.Word (Word16)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Query qualified as QueryCodec
import Fleetholm.Backend.Klipper.Endstop qualified as EndstopCodec
import Fleetholm.Backend.Klipper.Trigger qualified as TriggerCodec
import Fleetholm.Backend.Klipper.Shutdown qualified as ShutdownCodec
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.TMCUART qualified as Codec
import Fleetholm.Config.Klipper qualified as SourceConfig
import Fleetholm.Diagnostic (Report (..), Located (..), Span (..), Source (..))
import Fleetholm.Driver.TMC2209 qualified as Chip
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Identify qualified as Identify
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Compile qualified as Compile
import Fleetholm.Motion.Machine qualified as Machine
import Fleetholm.Vector (Vector3 (..))
import Fleetholm.Motion.Steps qualified as Steps
import Fleetholm.Motion.StepProgress qualified as StepProgress
import Fleetholm.Motion.Compression qualified as Compression
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Host.Klipper.Position qualified as Position
import Fleetholm.Host.Klipper.Contact qualified as Contact
import Fleetholm.Host.Klipper.Probe qualified as Probe
import Fleetholm.IR qualified as IR
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as QueryOwner
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.UART qualified as UART
import Fleetholm.Runtime.Driver.TMC2209 qualified as Driver
import Fleetholm.Runtime.ClockObservation qualified as Observation
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Run qualified as Run
import Fleetholm.Runtime.Klipper.Trigger qualified as TriggerRuntime
import Fleetholm.Host.Klipper.Trigger qualified as TriggerHost
import Fleetholm.Host.Klipper.Search qualified as Search
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Outbox qualified as Outbox
import Fleetholm.Runtime.Reliable qualified as Reliable
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.RoundTrip qualified as RT
import Fleetholm.Runtime.Stream qualified as Stream
import Fleetholm.Runtime.Transmission qualified as Transmission
import Fleetholm.Runtime.Transport.Handle qualified as Port
import System.IO
import System.Environment (getExecutablePath)
import System.Process (CreateProcess (..), StdStream (..), proc, terminateProcess, waitForProcess, withCreateProcess)
import System.Timeout (timeout)
import GHC.IO.SubSystem (isWindowsNativeIO)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    TriggerTimerChecks.run
    mapM_ (\mode -> withPeer mode (Acquisition.run mode)) ["adc","adc-timeout","adc-malformed","adc-reactive"]
    finished <- timeout 60000000 $ do
            raw <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
            expected <- right (Dictionary.parse raw)
            observed <- withPeer "identify" $ do
                now <- Port.now
                capacity <- liftIO (right (Reliable.limits 1 63))
                seed <- liftIO (right (W.sequenceNumber 7))
                rate <- liftIO (right (Transmission.bitRate 250000))
                timing <- liftIO (right (RT.config RT.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000))))
                let scheduled = Link.start capacity seed rate timing now
                    (offered,_) = Link.run scheduled (Link.send now W.emptyPayload [] ())
                output <- liftIO (right offered >>= \case Link.Emit value -> pure value; other -> fail (show other))
                refused <- Port.submit output
                liftIO (check "handle transport refuses a scheduled-service output before writing" (refused == Left Port.RequiresScheduledService))
                connection <- liftIO (right (Connection.discoverBuffered capacity seed rate timing now (C.after (seconds 5) now)))
                outcome <- Run.identify (Run.Options (C.after (seconds 5) now) Replay.Contiguous) (const (pure ())) connection
                case outcome of
                    Run.Completed dictionary settled -> do
                        at <- Port.now
                        -- Pure branches use a later virtual time so the previous
                        -- write's nominal pacing cannot depend on test CPU speed.
                        liftIO (ClockQuery.run dictionary (C.after (seconds 1) at) settled (Right ()))
                        liftIO (PositionQuery.run dictionary (C.after (seconds 1) at) settled (Right ()))
                        liftIO (PositionReconciliation.run dictionary (C.after (seconds 1) at) settled (Right ()))
                        liftIO (Shutdown.run dictionary (C.after (seconds 1) at) settled (Right ()))
                        liftIO (Endstop.run dictionary (C.after (seconds 1) at) settled (Right ()))
                        liftIO (TriggerOwner.run (C.after (seconds 1) at) settled (Right ()))
                        liftIO (TriggerComposition.run (C.after (seconds 1) at) settled (Right ()))
                        liftIO (PublicationOwner.run (C.after (seconds 1) at) settled (Right ()))
                        liftIO (MoveStreaming.run (C.after (seconds 1) at) settled (Right ()))
                        (configured,hardware) <- configureDriver dictionary settled
                        let binding = motorBinding hardware
                            position = QueryCodec.StepperPosition (Image.objectId binding)
                        (switch,observedSwitch) <- sampleQuery (QueryCodec.Endstop (switchInput hardware)) configured
                        liftIO (check "configured endstop is queried over the existing pipe connection"
                            (QueryCodec.pinHigh (QueryOwner.reading switch)
                                && not (QueryCodec.reportedHoming (QueryOwner.reading switch))
                                && C.wireValue (QueryCodec.reportedNextClock (QueryOwner.reading switch)) == 0))
                        (before,positioned) <- sampleQuery position observedSwitch
                        liftIO (check "configured stepper reports its initial pulse count"
                            (QueryCodec.positionCount (QueryOwner.reading before) == 0))
                        (sampled,tracked) <- queryClock positioned
                        (published,horizon,firstTick) <- BufferedMotion.publish binding (freeMoves hardware) tracked sampled
                        liftIO (check "sample-derived start is after the deadline on the nonnominal peer clock"
                            (FixtureClock.coordinate horizon < C.tickPosition (fromInteger (C.tickCount firstTick))))
                        (queued,positionRead) <- sampleQuery position published
                        liftIO (check "queued future motion leaves the reported position unchanged"
                            (QueryOwner.receivedAt queued < horizon
                                && QueryCodec.positionCount (QueryOwner.reading queued) == 0))
                        (verified,triggerClock) <- queryClock positionRead
                        samples <- liftIO (right (EndstopCodec.sampling 180 4 12000 False))
                        triggerSchedule <- liftIO (right (TriggerRuntime.schedule firstTick 360000 1200000))
                        cancelAt <- Port.now
                        let stopPlan = TriggerRuntime.Plan (stopGroup hardware)
                                (TriggerRuntime.OnEndstop (switchInput hardware) samples)
                                (TriggerRuntime.motor (Image.objectId binding) :| []) triggerSchedule
                            expires = C.after (seconds 5) cancelAt
                            setupBy = min horizon (C.after (seconds 1) cancelAt)
                            requestedAt = C.after (seconds 2) cancelAt
                        activation <- liftIO (right (TriggerHost.begin stopPlan (Right ()) cancelAt setupBy expires triggerClock verified))
                        let ((),stopping) = TriggerRuntime.run activation (TriggerRuntime.cancelAt requestedAt TriggerCodec.hostRequest)
                        stopOutcome <- Run.trigger (Run.Options expires Replay.Contiguous) (const (pure ())) stopping
                        cancelled <- case stopOutcome of
                            Run.Stopped problem _ -> liftIO (fail (show problem))
                            Run.Completed report owner -> do
                                finishedAt <- Port.now
                                liftIO (check "library trigger owner returns the explicit cancellation reason"
                                    (TriggerCodec.triggerReason report == TriggerCodec.hostRequest))
                                liftIO (check "idle trigger monitoring wakes for a scheduled request after complete arming"
                                    (finishedAt >= requestedAt && null (Outbox.pending (TriggerRuntime.withdrawn owner))))
                                liftIO (maybe (fail "trigger cleanup did not release") pure (TriggerRuntime.release owner))
                        (stopped,_) <- sampleQuery position cancelled
                        liftIO (check "explicit group trigger cancels the pending motion before its scheduled start"
                            (QueryOwner.receivedAt stopped < horizon && QueryCodec.positionCount (QueryOwner.reading stopped) == 0))
                        pure dictionary
                    Run.Stopped problem _ -> liftIO (fail (show problem))
            check "real pipe I/O identifies the same firmware dictionary" (observed == expected)
            forM_ ["search","search-readback-shutdown","search-contact","search-contact-confirmation","search-contact-unreported","search-renew","search-timeout",
                    "search-multi-contact","search-multi-readback-shutdown","probe-query-shutdown","probe-invalid-evidence",
                    "probe-offset-grid","probe-corexy"] $ \mode -> withPeer mode $ do
                connection <- pendingIdentificationWithMetadata
                now <- Port.now
                discovered <- Run.identify (Run.Options (C.after (seconds 5) now) Replay.Contiguous)
                    (const (pure ())) connection
                case discovered of
                    Run.Stopped problem _ -> liftIO (fail (show problem))
                    Run.Completed dictionary identified -> searchMotion mode dictionary identified
            withPeer "shutdown-on-clock" $ do
                connection <- pendingIdentification
                at <- Port.now
                let options = Run.Options (C.after (seconds 5) at) Replay.Contiguous
                identified <- Run.identify options (const (pure ())) connection
                settled <- case identified of
                    Run.Completed _ state -> pure state
                    Run.Stopped problem _ -> liftIO (fail (show problem))
                now <- Port.now
                owner <- liftIO (right (QueryOwner.begin QueryCodec.Uptime () now (Run.deadline options) settled))
                reports <- liftIO (newIORef (0 :: Int))
                let observe (Connection.ShutdownReported (ShutdownCodec.Shutdown 123 7)) = liftIO (modifyIORef' reports (+1))
                    observe _ = pure ()
                outcome <- Run.query options observe owner
                liftIO (check "real I/O runner stops on firmware shutdown, not a query timeout" (case outcome of
                    Run.Stopped (Run.Protocol (QueryOwner.Transport
                        (Connection.Unavailable (Connection.DeviceShutdown (ShutdownCodec.Shutdown 123 7))))) _ -> True
                    _ -> False))
                count <- liftIO (readIORef reports)
                liftIO (check "real I/O forwards the typed shutdown report" (count == 1))
            withPeer "idle" $ do
                (output,_) <- bufferedOutput
                Port.submit output >>= liftIO . right
                duplicate <- Port.submit output
                liftIO (check "one driver write stays owned until its completion is consumed" (duplicate == Left Port.WriteBusy))
                connection <- pendingIdentification
                now <- Port.now
                outcome <- Run.identify (Run.Options (C.after (seconds 5) now) Replay.Contiguous) (const (pure ())) connection
                liftIO (check "runner preserves the issued state when a busy driver rejects submission"
                    (case outcome of
                        Run.Stopped (Run.Submission Port.WriteBusy) retained -> Connection.inFlight retained == 1
                            && Connection.writePending retained
                        _ -> False))
            withPeer "idle" $ do
                connection <- pendingIdentification
                now <- Port.now
                let (offered,writing) = Connection.run connection (Connection.service now Replay.Contiguous)
                output <- liftIO (right offered >>= \case Link.Emit value -> pure value; other -> fail (show other))
                Port.submit output >>= liftIO . right
                start <- Port.now
                let deadline = C.after (seconds (1/100)) start
                outcome <- Run.identify (Run.Options deadline Replay.Contiguous) (const (pure ())) writing
                liftIO (check "runner deadline retains the outstanding identification command"
                    (case outcome of
                        Run.Stopped (Run.Expired at) retained -> at == deadline
                            && Connection.inFlight retained == 1 && Connection.dictionary retained == Nothing
                        _ -> False))
            withPeer "idle" $ do
                connection <- pendingIdentification
                deadline <- Port.now
                outcome <- Run.identify (Run.Options deadline Replay.Contiguous) (const (pure ())) connection
                liftIO (check "expired runner does not publish a new command"
                    (case outcome of
                        Run.Stopped (Run.Expired _) retained -> retained == connection
                        _ -> False))
            withPeer "eof-on-request" $ do
                connection <- pendingIdentification
                now <- Port.now
                outcome <- Run.identify (Run.Options (C.after (seconds 5) now) Replay.Contiguous) (const (pure ())) connection
                liftIO (check "runner reports EOF with the unacknowledged command retained"
                    (case outcome of
                        Run.Stopped Run.EndOfInput retained -> Connection.inFlight retained == 1
                        _ -> False))
            withPeer "idle" $ do
                start <- Port.now
                let deadline = C.after (seconds (1/100)) start
                (at,event) <- Port.next (Just deadline)
                liftIO (check "deadline wakes while the pipe reader is blocked"
                    (at >= deadline && case event of Port.Wake -> True; _ -> False))
            withPeer "closed" $ do
                (_,event) <- Port.next Nothing
                liftIO (check "EOF is an event, not a successful response" (case event of Port.Closed -> True; _ -> False))
            withPeer "no-input" $ do
                _ <- Port.next Nothing
                connection <- pendingIdentification
                now <- Port.now
                outcome <- Run.identify (Run.Options (C.after (seconds 5) now) Replay.Contiguous) (const (pure ())) connection
                liftIO (check "runner applies the failed-write callback and retains the unaccepted command"
                    (case outcome of
                        Run.Stopped (Run.WriteFailure _ Nothing) retained -> Connection.inFlight retained == 1
                            && not (Connection.writePending retained)
                        _ -> False))
            withPeer "no-input" $ do
                (_,ready) <- Port.next Nothing
                liftIO (check "peer closed its input before the write attempt"
                    (case ready of Port.Input bytes -> bytes == B.singleton 1; _ -> False))
                (output,writing) <- bufferedOutput
                Port.submit output >>= liftIO . right
                (at,event) <- Port.next Nothing
                case event of
                    Port.WriteFailed token _ -> do
                        let (result,failed) = Link.run writing (Link.complete at token Link.Failed)
                        liftIO (right result)
                        liftIO (check "failed OS write retains the unaccepted command for explicit recovery"
                            (token == Link.identifier output && length (Link.pending failed) == 1 && Link.activeOutput failed == Nothing))
                    other -> liftIO (fail ("expected write failure, got " ++ show other))
                rejected <- Port.submit output
                liftIO (check "failed handle transport refuses subsequent writes" (rejected == Left Port.TransportClosed))
            exceptional <- try @IOException (withPeer "idle" (liftIO (ioError (userError "caller failure"))) :: IO ())
            check "caller exceptions leave the I/O scope without hanging" (isLeft exceptional)
    check "pipe transport test completes within its wall-clock bound" (finished == Just ())
    putStrLn "handle transport: subprocess discovery, configuration, driver register program, clock sampling, compiled motion with lost-ACK replay, stopped-counter reconciliation and retraction, publication credit, notices, retained timeout state, timed-output rejection, idle deadlines, EOF, write failure and exceptional shutdown passed"

-- A library client composes startup and the five-exchange driver program on
-- one connection. Only the fixture peer knows how to answer emitted bytes.
data LimitSwitch
data MotionStop
data SecondMotor

searchMotion :: String -> Dictionary.Dictionary
    -> Connection.Session link device (Either Configure.Attempt ()) -> Port.Transport link ()
searchMotion mode dictionary identified = do
    (configured,hardware) <- configureDriverWith (multiPeer mode) dictionary identified
    (settled,tracked) <- queryClock configured
    now <- Port.now
    let setupBy = C.after (seconds 2) now
        options = Search.Options setupBy (C.after (seconds 7) now) Replay.Contiguous
        binding = motorBinding hardware
        source | multiPeer mode = "G1 X1 Y0.5 F60\n"
               | mode == "search-contact-confirmation" = "G1 X1 F300\n"
               | otherwise = "G1 X1 F60\n"
    profile <- liftIO (right (if mode == "probe-corexy" then Sim.coreXY else Sim.cartesian))
    (nominalLowering,program) <- BufferedMotion.preparePlan profile source tracked setupBy settled
    tolerance <- liftIO (right (Compression.maxEarlyTicks (if mode == "probe-corexy" then 1 else 0)))
    spacing <- liftIO (right (Steps.pitch (millimetres (1/100))))
    let shifted = mode == "probe-offset-grid"
        lowering = nominalLowering {Host.compressionTolerance=tolerance}
        grid = if shifted then Steps.grid spacing (millimetres (1/5)) else Sim.grid profile
        initial = Steps.stepIndex (if shifted then -20 else 0)
    output <- liftIO (right (Host.channel lowering Path.MotorA grid initial program))
    when (mode == "probe-corexy") (liftIO (checkEarlyTicks 1 output))
    (before,observed) <- sampleQuery (QueryCodec.StepperPosition (Image.objectId binding)) settled
    expected <- liftIO (right (Position.expect binding output before))
    (trackedSecond,ready) <- case secondBinding hardware of
        Nothing -> pure (Nothing,observed)
        Just other -> do
            otherOutput <- liftIO (right (Host.channel lowering Path.MotorB (Sim.grid profile) (Steps.stepIndex 0) program))
            when (mode == "probe-corexy") (liftIO (checkEarlyTicks 1 otherOutput))
            (prior,next) <- sampleQuery (QueryCodec.StepperPosition (Image.objectId other)) observed
            expectedOther <- liftIO (right (Position.expect other otherOutput prior))
            pure (Just (Preload.channel other otherOutput,expectedOther),next)
    batch <- liftIO (right (Preload.assemble (freeMoves hardware)
        (Preload.channel binding output :| [channel | Just (channel,_) <- [trackedSecond]])))
    when (mode == "probe-corexy") $ do
        other <- liftIO (maybe (fail "CoreXY needs both motors") pure (secondBinding hardware))
        exactA <- liftIO (right (Host.channel nominalLowering Path.MotorA grid initial program))
        exactB <- liftIO (right (Host.channel nominalLowering Path.MotorB (Sim.grid profile) (Steps.stepIndex 0) program))
        liftIO (check "zero-error CoreXY publication exceeds the same finite move pool"
            (case Preload.assemble (freeMoves hardware) (Preload.channel binding exactA :| [Preload.channel other exactB]) of
                Left faults -> any (\case Preload.InsufficientMoves demand capacity -> demand > fromIntegral capacity; _ -> False) faults
                Right _ -> False))
        liftIO (putStrLn ("CoreXY one-tick compression fits " ++ show (Preload.moveCount batch)
            ++ " moves in the unchanged " ++ show (freeMoves hardware) ++ "-slot pool; all pulse timing bounds checked"))
    let samplePeriod = if mode == "search-contact-confirmation" then 12000 else 180
    samples <- liftIO (right (EndstopCodec.sampling samplePeriod 4 12000 False))
    -- Legacy cases fit within one lease; timed cases must renew to finish.
    let (period,lease) = if timedPeer mode then (600000,4800000) else (60000000,120000000)
    schedule <- liftIO (right (TriggerRuntime.schedule (Preload.earliestStart batch) period lease))
    let motors = case secondBinding hardware of
            Nothing -> TriggerRuntime.motor (Image.objectId binding) :| []
            Just second -> TriggerRuntime.motor (Image.objectId second) :| [TriggerRuntime.motor (Image.objectId binding)]
        plan = TriggerRuntime.Plan (stopGroup hardware) (TriggerRuntime.OnEndstop (switchInput hardware) samples) motors schedule
    refused <- Search.run options tracked batch plan {TriggerRuntime.motors=
        TriggerRuntime.motor (Image.objectId binding) :| [TriggerRuntime.motor (Image.objectId binding)]}
        (const (pure ())) (Right ()) ready
    liftIO (check "search rejects duplicate stop ownership before changing the connection"
        (case refused of Search.Rejected _ retained -> retained == ready; _ -> False))
    let probe = Probe.Plan (stopGroup hardware) (switchInput hardware) samples schedule
    expired <- Probe.run options {Search.finishBy=now} tracked batch probe (const (pure ())) (Right ()) ready
    liftIO (check "an expired contact-readback budget rejects before motion changes the connection"
        (case expired of Probe.Rejected QueryOwner.InvalidDeadline retained -> retained == ready; _ -> False))
    result <- Probe.run options tracked batch probe (const (pure ())) (Right ()) ready
    case (mode,result) of
        (_,Probe.Finished report counters contactEvidence released) | mode `notElem` ["search-readback-shutdown","search-multi-readback-shutdown"] -> do
            sample <- liftIO (maybe (fail "search omitted its motor counter") pure
                (Search.counter (Image.objectId binding) counters))
            let count = QueryOwner.reading sample
                reason = TriggerCodec.triggerReason report
                cutoff = Tracking.pastTick tracked (Preload.endTick batch)
            reconciled <- liftIO (right (Position.reconcile expected counters))
            let commands = [chunk | Host.Run chunk <- Host.events output]
                progress = foldl' (flip StepProgress.append) (StepProgress.start initial) commands
            progressed <- liftIO (right (StepProgress.observe (QueryOwner.reading reconciled) progress))
            liftIO (check "the readback constrains command-prefix progress independently of its timer coordinates"
                (StepProgress.minimumPulses progressed == toInteger count
                    && StepProgress.enteredRuns progressed > 0
                    && StepProgress.enteredRuns progressed <= toInteger (length commands)))
            liftIO (check "reconciliation retains the readback bracket and commanded step index"
                (Steps.stepCount (QueryOwner.reading reconciled) == Steps.stepCount initial+toInteger count
                    && QueryOwner.issuedAt reconciled == QueryOwner.issuedAt sample
                    && QueryOwner.receivedAt reconciled == QueryOwner.receivedAt sample))
            liftIO (check ("search termination and commanded counter: " ++ mode) (case mode of
                "search-contact" -> reason == TriggerCodec.endstopHit && count == 40 && QueryOwner.receivedAt sample < cutoff
                "search-contact-confirmation" -> reason == TriggerCodec.endstopHit && count == 41 && QueryOwner.receivedAt sample < cutoff
                "probe-offset-grid" -> reason == TriggerCodec.endstopHit && count == 40 && QueryOwner.receivedAt sample < cutoff
                "probe-corexy" -> reason == TriggerCodec.endstopHit && count == 40 && QueryOwner.receivedAt sample < cutoff
                "search-multi-contact" -> reason == TriggerCodec.endstopHit && count == 40 && QueryOwner.receivedAt sample < cutoff
                "search-contact-unreported" -> reason == TriggerCodec.endstopHit && count == 40 && QueryOwner.issuedAt sample >= cutoff
                "search-timeout" -> reason == TriggerCodec.commsTimeout && count > 0 && count < 80 && QueryOwner.receivedAt sample < cutoff
                _ -> reason == TriggerCodec.pastEndTime && count == 80 && QueryOwner.issuedAt sample >= cutoff))
            liftIO (check "cleanup and readback leave no outstanding command or write"
                (Connection.inFlight released == 0 && not (Connection.writePending released)))
            when (mode == "search") $ liftIO (check "legacy no-report witness finishes within the initial lease"
                (FixtureClock.coordinate (QueryOwner.receivedAt sample)
                    < C.tickPosition (fromInteger (C.tickCount (TriggerRuntime.initialExpiry schedule)))))
            forM_ (secondBinding hardware) $ \second -> do
                other <- liftIO (maybe (fail "search omitted its second counter") pure
                    (Search.counter (Image.objectId second) counters))
                liftIO (check "one trigger stops both axes; readback retains distinct values and observation intervals"
                    (QueryOwner.reading other == (if mode == "probe-corexy" then -13 else -20)
                        && QueryOwner.receivedAt sample <= QueryOwner.issuedAt other
                        && QueryOwner.receivedAt other < cutoff))
            forM_ trackedSecond $ \(_,expectedOther) -> do
                reconciledOther <- liftIO (right (Position.reconcile expectedOther counters))
                liftIO (check "reversed direction readback reconciles to the positive geometric index"
                    (Steps.stepCount (QueryOwner.reading reconciledOther) == (if mode == "probe-corexy" then 13 else 20)))
            liftIO (check "only an endstop stop supplies sampling evidence"
                (case contactEvidence of Nothing -> reason /= TriggerCodec.endstopHit; Just _ -> reason == TriggerCodec.endstopHit))
            forM_ contactEvidence $ \evidence -> do
                let endstopRead = Probe.endstopReadback evidence
                    contact = Probe.contact evidence
                liftIO (check "contact evidence is acquired after stopped-counter readback"
                    (QueryOwner.issuedAt endstopRead >= QueryOwner.receivedAt sample))
                let ticks = concat [toList (Compression.expand (Compression.anchor chunk) (Compression.command chunk))
                                  | Host.Run chunk <- Host.events output]
                    start = C.tickCount (TriggerRuntime.startTick schedule)
                    rest = toInteger (EndstopCodec.restTicks samples)
                threshold <- liftIO (case drop 39 ticks of tick:_ -> pure (C.tickCount tick); _ -> fail "missing contact pulse")
                let first = start + ((threshold-start+rest-1) `div` rest)*rest
                liftIO (check "post-cleanup query retains the successful sampling candidate independently of report delivery"
                    (not (QueryCodec.reportedHoming (QueryOwner.reading endstopRead))
                        && Contact.firstSampleTick contact == C.tick first
                        && Contact.confirmationTick contact == C.tick (first+EndstopCodec.confirmationTicks samples)))
                let firstIndex = Host.scheduledIndexAt output (Contact.firstSampleTick contact)
                    confirmingIndex = Host.scheduledIndexAt output (Contact.confirmationTick contact)
                liftIO (check "compiled historical indices distinguish the candidate from the final sampled stop"
                    (Steps.stepCount firstIndex == Steps.stepCount initial+40 && confirmingIndex == QueryOwner.reading reconciled))
                when (mode == "search-contact-confirmation") $ liftIO $ do
                    check "confirmation travel is retained rather than assigned to the first contact sample"
                        (Steps.stepCount confirmingIndex-Steps.stepCount firstIndex == 1)
                    putStrLn "probe timing: first sample at index 40, confirming sample and stopped readback at 41 (12.5 micrometres of commanded travel)"
            when (mode == "search-contact" || shifted) $ do
                when shifted $ liftIO (check "the shifted grid maps a stopped counter to its commanded coordinate"
                    (Steps.gridPosition grid (QueryOwner.reading reconciled) == millimetres (2/5)))
                retractMotion hardware grid (QueryOwner.reading reconciled) (if shifted then 25 else 20) released
            when (mode == "probe-corexy") $ case trackedSecond of
                Nothing -> liftIO (fail "CoreXY continuation needs both motor observations")
                Just (_,expectedOther) -> do
                    other <- liftIO (right (Position.reconcile expectedOther counters))
                    retractCoreXY hardware profile (QueryOwner.reading reconciled) (QueryOwner.reading other) released
        ("search-readback-shutdown",Probe.MotionRetained (Search.ReadbackRetained report _ 1
            (Run.Stopped (Run.Protocol (QueryOwner.Transport (Connection.Unavailable (Connection.DeviceShutdown _)))) owner))) ->
            liftIO (check "failed readback retains the established stop report and the actual failed query owner"
                (TriggerCodec.triggerReason report == TriggerCodec.pastEndTime && QueryOwner.release owner == Nothing))
        ("search-multi-readback-shutdown",Probe.MotionRetained (Search.ReadbackRetained report counters 4
            (Run.Stopped (Run.Protocol (QueryOwner.Transport (Connection.Unavailable (Connection.DeviceShutdown _)))) owner))) -> do
            second <- liftIO (maybe (fail "partial-readback fixture needs a second motor") pure (secondBinding hardware))
            first <- liftIO (maybe (fail "a later query failure discarded the first counter") pure
                (Search.counter (Image.objectId binding) counters))
            liftIO (check "partial readback retains the stop reason and first counter, without fabricating the second"
                (TriggerCodec.triggerReason report == TriggerCodec.endstopHit && QueryOwner.reading first == 40
                    && Search.counter (Image.objectId second) counters == Nothing && QueryOwner.release owner == Nothing))
            _ <- liftIO (right (Position.reconcile expected counters))
            forM_ trackedSecond $ \(_,expectedOther) -> liftIO (check "reconciliation preserves an absent later readback"
                (case Position.reconcile expectedOther counters of
                    Left problems -> Position.MissingCounter 4 `elem` problems
                    Right _ -> False))
        ("probe-query-shutdown",Probe.ReadbackRetained report counters
            (Run.Stopped (Run.Protocol (QueryOwner.Transport (Connection.Unavailable (Connection.DeviceShutdown _)))) owner)) -> do
            after <- liftIO (right (Position.reconcile expected counters))
            liftIO (check "failed endstop readback retains motion evidence and its actual query owner"
                (TriggerCodec.triggerReason report == TriggerCodec.endstopHit
                    && Steps.stepCount (QueryOwner.reading after) == 40 && QueryOwner.release owner == Nothing))
        ("probe-invalid-evidence",Probe.EvidenceRejected report counters raw
            (Probe.ContactProblem (Contact.CounterResolution _ _ C.NoCandidate)) released) -> do
            after <- liftIO (right (Position.reconcile expected counters))
            liftIO (check "inconsistent contact history retains raw evidence and the settled connection"
                (TriggerCodec.triggerReason report == TriggerCodec.endstopHit
                    && Steps.stepCount (QueryOwner.reading after) == 40
                    && QueryOwner.issuedAt raw >= QueryOwner.receivedAt after
                    && Connection.inFlight released == 0 && not (Connection.writePending released)))
        _ -> liftIO (fail (show result))

-- Resume through the existing host API on the SAME configured connection.
-- The caller supplies its coordinate map. The expected reverse count is an
-- independent fixture assertion, not used to compile the requested displacement.
-- Starting coordinates remain commanded bookkeeping, not a physical reference.
retractMotion :: Configured device -> Steps.Grid Length BufferedMotion.Motor -> Steps.StepIndex BufferedMotion.Motor -> Int32
    -> Connection.Session link device (Either Configure.Attempt ()) -> Port.Transport link ()
retractMotion hardware grid initial expectedReverse connection = do
    (pressed,observed) <- sampleQuery (QueryCodec.Endstop (switchInput hardware)) connection
    liftIO (check "a new operation does not erase the pressed switch"
        (not (QueryCodec.pinHigh (QueryOwner.reading pressed))))
    (report,raw,after,retracted) <- moveFromIndex hardware grid initial
        (millimetres (-0.25)) (millimetresPerSecond 1) TriggerRuntime.NoEndstop observed
    liftIO (check "post-stop clock reset preserves the counter and retraction starts from the reconciled index"
        (TriggerCodec.triggerReason report == TriggerCodec.pastEndTime
            && QueryOwner.reading raw == 40-expectedReverse
            && Steps.stepCount (QueryOwner.reading after) == Steps.stepCount initial-toInteger expectedReverse))
    (released,ready) <- sampleQuery (QueryCodec.Endstop (switchInput hardware)) retracted
    liftIO (check "retraction releases the same switch before a second approach"
        (QueryCodec.pinHigh (QueryOwner.reading released)
            && QueryOwner.issuedAt released >= QueryOwner.receivedAt after))
    samples <- liftIO (right (EndstopCodec.sampling 180 4 12000 False))
    (secondReport,secondRaw,secondIndex,reprobed) <- moveFromIndex hardware grid (QueryOwner.reading after)
        (millimetres 0.5) (millimetresPerSecond 0.5)
        (TriggerRuntime.OnEndstop (switchInput hardware) samples) ready
    (pressedAgain,_) <- sampleQuery (QueryCodec.Endstop (switchInput hardware)) reprobed
    liftIO (check "slower reprobe stops at the persistent switch threshold, not a per-batch pulse ordinal"
        (TriggerCodec.triggerReason secondReport == TriggerCodec.endstopHit
            && QueryOwner.reading secondRaw == 40 && QueryOwner.reading secondIndex == initial
            && not (QueryCodec.pinHigh (QueryOwner.reading pressedAgain))))

moveFromIndex :: Configured device -> Steps.Grid Length BufferedMotion.Motor -> Steps.StepIndex BufferedMotion.Motor
    -> Quantity Length Double -> Quantity Speed Double
    -> TriggerRuntime.Detection LimitSwitch device
    -> Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (TriggerCodec.Report MotionStop device,QueryOwner.Sample Int32,
        QueryOwner.Sample (Steps.StepIndex BufferedMotion.Motor),Connection.Session link device (Either Configure.Attempt ()))
moveFromIndex hardware grid initial displacement speed detection connection = do
    (settled,tracked) <- queryClock connection
    now <- Port.now
    let setupBy = C.after (seconds 2) now
        options = Search.Options setupBy (C.after (seconds 5) now) Replay.Contiguous
        binding = motorBinding hardware
        location = Span (Source "probe-cycle" 1) 1 1
    x <- liftIO (maybe (fail "unrepresentable commanded start") pure (approximate (Steps.gridPosition grid initial)))
    start <- liftIO (maybe (fail "invalid fixture start") pure (IR.position (IR.XYZE (inMillimetres x) 0 0 0)))
    target <- liftIO (maybe (fail "invalid fixture target") pure (IR.position (IR.XYZE (inMillimetres (add x displacement)) 0 0 0)))
    feed <- liftIO (maybe (fail "invalid fixture feed") pure (IR.feedRate (inMillimetresPerSecond speed)))
    profile <- liftIO (right Sim.cartesian)
    lowering <- BufferedMotion.prepareLowering profile tracked setupBy settled
    let Host.Report _ compiled = Host.fromIR (Sim.planner profile) Path.EndpointKnots start
            (IR.Program [Located location (IR.Move (IR.Motion target feed))])
    program <- liftIO (right compiled)
    output <- liftIO (right (Host.channel lowering Path.MotorA grid initial program))
    (before,ready) <- sampleQuery (QueryCodec.StepperPosition (Image.objectId binding)) settled
    expected <- liftIO (right (Position.expect binding output before))
    batch <- liftIO (right (Preload.assemble (freeMoves hardware) (Preload.channel binding output :| [])))
    schedule <- liftIO (right (TriggerRuntime.schedule (Preload.earliestStart batch) 600000 4800000))
    let plan = TriggerRuntime.Plan (stopGroup hardware) detection
            (TriggerRuntime.motor (Image.objectId binding) :| []) schedule
    outcome <- Search.run options tracked batch plan (const (pure ())) (Right ()) ready
    case outcome of
        Search.Finished report counters released -> do
            after <- liftIO (right (Position.reconcile expected counters))
            raw <- liftIO (maybe (fail "retraction omitted counter") pure (Search.counter (Image.objectId binding) counters))
            liftIO (check "each cycle leg settles command/write ownership"
                (Connection.inFlight released == 0 && not (Connection.writePending released)))
            pure (report,raw,after,released)
        _ -> liftIO (fail (show outcome))

-- Decode the emitted recurrence independently of chunk anchors, then compare
-- with every requested pulse. This bounds command timing, not physical accuracy.
checkEarlyTicks :: Integer -> Host.Output dimension source actuator device -> IO ()
checkEarlyTicks allowance output = do
    decoded <- Firmware.executeFrom (Host.anchorTick output)
        [command | Host.Device command <- Host.instructions output]
    let requested = concat [toList (Compression.requests chunk) | Host.Run chunk <- Host.events output]
    check "compression preserves every direction and the declared early-tick allowance"
        (length decoded == length requested && and
            [direction == Pulse.direction request && actual <= Pulse.atTick request
                && C.tickCount (Pulse.atTick request)-C.tickCount actual <= allowance
            | ((direction,actual),request) <- zip decoded requested])

-- Reconstruct one stopped commanded pose from two motor grids before compiling
-- the next tool-space move. Z and E remain at this fixture's supplied zeroes.
-- Readbacks are sequential, but the stopped motors stay unchanged between them.
retractCoreXY :: Configured device -> Sim.Profile -> Steps.StepIndex BufferedMotion.Motor -> Steps.StepIndex SecondMotor
    -> Connection.Session link device (Either Configure.Attempt ()) -> Port.Transport link ()
retractCoreXY hardware profile initialA initialB connection = do
    second <- liftIO (maybe (fail "CoreXY needs its second configured motor") pure (secondBinding hardware))
    let first = motorBinding hardware
        gridA = Sim.grid profile
        gridB = Sim.grid profile
        transform = Machine.transformOf (Compile.configuredMachine (Sim.planner profile))
        pose a b = Machine.fromActuators transform (Machine.ActuatorPosition
            (Vector3 (Steps.gridPosition gridA a) (Steps.gridPosition gridB b) (millimetres 0)))
        stopped@(Machine.ToolPosition (Vector3 x y z)) = pose initialA initialB
        target = Machine.ToolPosition (Vector3 (difference x (millimetres (1/4))) y z)
        toIR (Machine.ToolPosition coordinates) = do
            Vector3 px py pz <- traverse approximate coordinates
            IR.position (IR.XYZE (inMillimetres px) (inMillimetres py) (inMillimetres pz) 0)
    liftIO (check "CoreXY stop reconstruction uses both logical motor coordinates"
        (transform == Machine.CoreXY && stopped == Machine.ToolPosition (millimetres <$> Vector3 (53/160) (27/160) 0)))
    startPosition <- liftIO (maybe (fail "unrepresentable CoreXY start") pure (toIR stopped))
    targetPosition <- liftIO (maybe (fail "unrepresentable CoreXY target") pure (toIR target))
    feed <- liftIO (maybe (fail "invalid CoreXY retraction speed") pure (IR.feedRate 1))
    (settled,tracked) <- queryClock connection
    now <- Port.now
    let setupBy = C.after (seconds 2) now
        options = Search.Options setupBy (C.after (seconds 5) now) Replay.Contiguous
        location = Span (Source "corexy-retraction" 1) 1 1
        Host.Report _ compiled = Host.fromIR (Sim.planner profile) Path.EndpointKnots startPosition
            (IR.Program [Located location (IR.Move (IR.Motion targetPosition feed))])
    program <- liftIO (right compiled)
    lowering <- BufferedMotion.prepareLowering profile tracked setupBy settled
    outputA <- liftIO (right (Host.channel lowering Path.MotorA gridA initialA program))
    outputB <- liftIO (right (Host.channel lowering Path.MotorB gridB initialB program))
    (beforeA,next) <- sampleQuery (QueryCodec.StepperPosition (Image.objectId first)) settled
    (beforeB,ready) <- sampleQuery (QueryCodec.StepperPosition (Image.objectId second)) next
    expectedA <- liftIO (right (Position.expect first outputA beforeA))
    expectedB <- liftIO (right (Position.expect second outputB beforeB))
    batch <- liftIO (right (Preload.assemble (freeMoves hardware)
        (Preload.channel first outputA :| [Preload.channel second outputB])))
    schedule <- liftIO (right (TriggerRuntime.schedule (Preload.earliestStart batch) 600000 4800000))
    let plan = TriggerRuntime.Plan (stopGroup hardware) TriggerRuntime.NoEndstop
            (TriggerRuntime.motor (Image.objectId first) :| [TriggerRuntime.motor (Image.objectId second)]) schedule
    outcome <- Search.run options tracked batch plan (const (pure ())) (Right ()) ready
    case outcome of
        Search.Finished report counters released -> do
            afterA <- liftIO (right (Position.reconcile expectedA counters))
            afterB <- liftIO (right (Position.reconcile expectedB counters))
            rawA <- liftIO (maybe (fail "missing CoreXY A readback") pure (Search.counter (Image.objectId first) counters))
            rawB <- liftIO (maybe (fail "missing CoreXY B readback") pure (Search.counter (Image.objectId second) counters))
            liftIO (check "tool-X retraction changes both motor indices and respects reversed B wiring across zero"
                (TriggerCodec.triggerReason report == TriggerCodec.pastEndTime
                    && QueryOwner.reading rawA == 20 && QueryOwner.reading rawB == 7
                    && Steps.stepCount (QueryOwner.reading afterA) == 20 && Steps.stepCount (QueryOwner.reading afterB) == -7
                    && pose (QueryOwner.reading afterA) (QueryOwner.reading afterB) == target
                    && target == Machine.ToolPosition (millimetres <$> Vector3 (13/160) (27/160) 0)
                    && Connection.inFlight released == 0 && not (Connection.writePending released)))
            (switch,_) <- sampleQuery (QueryCodec.Endstop (switchInput hardware)) released
            liftIO (check "coupled retraction releases the persistent switch" (QueryCodec.pinHigh (QueryOwner.reading switch)))
        _ -> liftIO (fail (show outcome))

timedPeer :: String -> Bool
timedPeer mode = contactPeer mode || mode `elem` ["search-renew","search-timeout"]
contactPeer :: String -> Bool
contactPeer mode = multiPeer mode || mode `elem` ["search-contact","search-contact-confirmation","search-contact-unreported",
    "probe-query-shutdown","probe-invalid-evidence","probe-offset-grid"]
multiPeer :: String -> Bool
multiPeer mode = mode `elem` ["search-multi-contact","search-multi-readback-shutdown","probe-corexy"]
data Configured device = Configured
    { motorBinding :: Image.Binding BufferedMotion.Motor device
    , secondBinding :: Maybe (Image.Binding SecondMotor device)
    , switchInput :: EndstopCodec.Input LimitSwitch device
    , stopGroup :: TriggerCodec.Group MotionStop device, freeMoves :: Word16 }

configureDriver :: forall link device. Dictionary.Dictionary
    -> Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (Connection.Session link device (Either Configure.Attempt ()),Configured device)
configureDriver = configureDriverWith False
configureDriverWith :: forall link device. Bool -> Dictionary.Dictionary
    -> Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (Connection.Session link device (Either Configure.Attempt ()),Configured device)
configureDriverWith multiple dictionary connection = do
    let Report _ parsed = SourceConfig.parse "pipe-startup.cfg" "[mcu]\n"
    document <- liftIO (right parsed)
    let origin = SourceConfig.origin document
        spec = Image.Uart (Located origin "driver-uart") (Image.SingleWire (Located origin "PA5")) True
            (Located origin (seconds (1/40000)))
        motor = Image.Stepper (Located origin "motor") (Located origin "PA3") (Located origin "PA7")
            Signal.ActiveHigh Image.Normal (Located origin (seconds (2/1000000)))
        secondMotor = Image.Stepper (Located origin "second-motor") (Located origin "PA0") (Located origin "PA1")
            Signal.ActiveHigh Image.Reversed (Located origin (seconds (2/1000000)))
        limit = Image.Endstop (Located origin "limit") (Located origin "PA6") True
        token = Config.identity 0x12345678
        Report warnings compiled = Image.compile origin dictionary Stepper.RoundUpNominal token
            ((,,,,) <$> Image.uart spec <*> Image.stepper motor <*> Image.endstop limit
                <*> Image.trigger (Located origin "motion-stop")
                <*> (if multiple then Just <$> Image.stepper secondMotor else pure Nothing))
    image <- liftIO (right compiled)
    let (bus,binding,input,group,second) = Image.bindings image
    liftIO (check "exact UART bit period needs no rounding warning" (null warnings))
    now <- Port.now
    let deadline = C.after (seconds 5) now
    owner <- liftIO (right (Configure.begin (Configure.fromImage 0 image) Configure.RequireUnconfigured now deadline connection))
    configured <- Run.configure (Run.Options deadline Replay.Contiguous) (const (pure ())) owner
    (released,available) <- case configured of
        Run.Stopped problem _ -> liftIO (fail (show problem))
        Run.Completed established@(Configure.Established _ _ availableMoves) finished -> do
            liftIO (check "pipe startup verifies the configured identity and move capacity"
                (established == Configure.Established Configure.Created (Config.Status True token False 64) 64))
            next <- liftIO (maybe (fail "configured owner did not release") pure (Configure.release finished))
            pure (next,availableMoves)
    notices <- liftIO (newIORef (0 :: Int))
    let observe notice = case notice of
            Connection.Unparsed bytes | bytes == B.pack [10,3,99] -> liftIO (modifyIORef' notices (+1))
            _ -> pure ()
        exchange :: Chip.Request -> State.StateT (Connection.Session link device (Either Configure.Attempt ()))
            (Port.Transport link) (Either String B.ByteString)
        exchange command = do
            state <- State.get
            at <- lift Port.now
            let expires = C.after (seconds 5) at
            pending <- liftIO (right (UART.begin bus command (Right ()) at expires state))
            outcome <- lift (Run.uart (Run.Options expires Replay.Contiguous) observe pending)
            case outcome of
                Run.Stopped problem _ -> liftIO (fail (show problem))
                Run.Completed bytes finished -> do
                    next <- liftIO (maybe (fail "UART owner did not release") pure (UART.release finished))
                    State.put next
                    pure (Right bytes)
    slave <- liftIO (right (Chip.address 0))
    let mode = case Signal.driverMode (Image.signal binding) of Signal.SingleEdgeMode -> Chip.RisingEdge; Signal.BothEdgeMode -> Chip.BothEdges
    (outcome,settled) <- State.runStateT (Driver.run slave exchange (Driver.configureEdges mode)) released
    verified <- liftIO (right outcome)
    count <- liftIO (readIORef notices)
    liftIO (check "real I/O driver readback preserves other bits, rolls IFCNT over, and forwards each unrelated response"
        (Driver.verifiedChopper verified == 0x10000053 && count == 5
            && Connection.inFlight settled == 0 && not (Connection.writePending settled)))
    pure (settled,Configured binding second input group available)

sampleQuery :: QueryCodec.Query device value -> Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (QueryOwner.Sample value,Connection.Session link device (Either Configure.Attempt ()))
sampleQuery query state = do
    now <- Port.now
    let expires = C.after (seconds 5) now
    owner <- liftIO (right (QueryOwner.begin query (Right ()) now expires state))
    outcome <- Run.query (Run.Options expires Replay.Contiguous) (const (pure ())) owner
    case outcome of
        Run.Stopped problem _ -> liftIO (fail (show problem))
        Run.Completed observed finished -> do
            next <- liftIO (maybe (fail "query owner did not release") pure (QueryOwner.release finished))
            pure (observed,next)

queryClock :: forall link device. Connection.Session link device (Either Configure.Attempt ())
    -> Port.Transport link (Connection.Session link device (Either Configure.Attempt ()),Tracking.Tracker device)
queryClock connection = do
    (uptime,next) <- sampleQuery QueryCodec.Uptime connection
    (counter,settled) <- sampleQuery QueryCodec.Counter next
    let fixtureTick = C.floorTick . FixtureClock.coordinate
        lower observed = fixtureTick (QueryOwner.issuedAt observed)
        upper observed = fixtureTick (QueryOwner.receivedAt observed)
    range <- liftIO (right (C.tickRange (lower counter) (upper counter)))
    -- Explicit fixture assumption, not a band inferred from CLOCK_FREQ.
    slow <- liftIO (right (C.rate 11998800))
    fast <- liftIO (right (C.rate 12001200))
    band <- liftIO (right (Observation.rateBand slow fast))
    first <- liftIO (right (Observation.counterObservation (QueryOwner.issuedAt uptime)
        (QueryOwner.receivedAt uptime) (QueryOwner.reading uptime)))
    tracked <- liftIO (right (Tracking.counter (QueryOwner.issuedAt counter) (QueryOwner.receivedAt counter)
        (QueryOwner.reading counter) (Tracking.begin band first)))
    atReceipt <- liftIO (right (Tracking.predict tracked (QueryOwner.receivedAt counter)))
    let trueCoordinate = FixtureClock.coordinate (QueryOwner.receivedAt counter)
    liftIO (check "actual I/O samples feed the varying-rate tracker without losing the synthetic clock"
        (Observation.lower atReceipt <= trueCoordinate && trueCoordinate <= Observation.upper atReceipt))
    liftIO (check "pipe clock observations enclose the peer's synthetic 12 MHz +25 ppm timer sampling"
        (lower uptime <= QueryOwner.reading uptime && QueryOwner.reading uptime <= upper uptime
            && (case C.resolve range (QueryOwner.reading counter) of C.Unique _ -> True; _ -> False)
            && QueryOwner.issuedAt uptime <= QueryOwner.receivedAt uptime
            && QueryOwner.receivedAt uptime <= QueryOwner.issuedAt counter
            && QueryOwner.issuedAt counter <= QueryOwner.receivedAt counter
            && Connection.inFlight settled == 0 && not (Connection.writePending settled)))
    pure (settled,tracked)

data Device
pendingIdentification :: Port.Transport link (Connection.Session link Device ())
pendingIdentification = pendingIdentificationWithMetadata
pendingIdentificationWithMetadata :: Port.Transport link (Connection.Session link Device a)
pendingIdentificationWithMetadata = do
    now <- Port.now
    capacity <- liftIO (right (Reliable.limits 1 128))
    sequence' <- liftIO (right (W.sequenceNumber 0))
    rate <- liftIO (right (Transmission.bitRate 250000))
    timing <- liftIO (right (RT.config RT.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000))))
    liftIO (right (Connection.startBuffered capacity sequence' rate timing now (C.after (seconds 5) now)))

bufferedOutput :: Port.Transport link (Link.Output link,Link.Session link Device ())
bufferedOutput = do
    now <- Port.now
    capacity <- liftIO (right (Reliable.limits 1 128))
    sequence' <- liftIO (right (W.sequenceNumber 0))
    rate <- liftIO (right (Transmission.bitRate 250000))
    timing <- liftIO (right (RT.config RT.MeasuredFirst (seconds (25/1000)) (seconds 5) (seconds (1/1000))))
    let initial = Link.startBuffered capacity sequence' rate timing now
        (offered,writing) = Link.run initial (Link.send now W.emptyPayload [] ())
    output <- liftIO (right offered >>= \case Link.Emit value -> pure value; other -> fail (show other))
    pure (output,writing)

withPeer :: String -> (forall link. Port.Transport link a) -> IO a
withPeer mode action = do
    when isWindowsNativeIO (fail "subprocess transport fixture requires --io-manager=mio; WinIO shutdown remains unresolved")
    executable <- getExecutablePath
    withCreateProcess (proc executable ["--transport-peer",mode]) {std_in=CreatePipe,std_out=CreatePipe} $ \input output _ process ->
        case (input,output) of
            (Just hostWrite,Just hostRead) -> do
                value <- Port.withHandles hostRead hostWrite (terminateProcess process) action
                _ <- waitForProcess process
                pure value
            _ -> fail "subprocess pipes were not created"

peerMain :: String -> IO ()
peerMain mode = do
    mapM_ (\handle -> hSetBinaryMode handle True >> hSetBuffering handle NoBuffering) [stdin,stdout]
    case mode of
        _ | mode `elem` ["adc","adc-timeout","adc-malformed","adc-reactive"] -> Acquisition.peerMain mode
        _ | mode `elem` ["identify","shutdown-on-clock","search","search-readback-shutdown"] || timedPeer mode -> do
            raw <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
            peer mode (BL.toStrict (Zlib.compress (BL.fromStrict raw))) stdin stdout
        "idle" -> forever (threadDelay 1000000)
        "closed" -> hClose stdout >> forever (threadDelay 1000000)
        "eof-on-request" -> B.hGetSome stdin 4096 >> hClose stdout >> forever (threadDelay 1000000)
        "no-input" -> do
            hClose stdin
            B.hPut stdout (B.singleton 1)
            hFlush stdout
            forever (threadDelay 1000000)
        _ -> fail "unknown transport peer mode"

peer :: String -> B.ByteString -> Handle -> Handle -> IO ()
peer mode compressed input output = do
    sequence' <- right (W.sequenceNumber 0)
    loop Stream.empty ((sequence',ConfigurationPeer.initial sequence',UARTPeer.initialPeer,Map.empty),Timers.empty)
  where
    motionFor = Map.findWithDefault BufferedMotion.initial
    switchHigh position = not (contactPeer mode) || position < 40
    stopMotor at moving motor = do
        stopped <- BufferedMotion.halt at (motionFor motor moving)
        pure (Map.insert motor stopped moving)
    loop decoder prior = do
        current <- advance prior
        -- Bounded polling wakes the MCU timers even when the host is silent.
        -- The virtual event coordinates, not this polling latency, stop pulses.
        ready <- if timedPeer mode then hWaitForInput input 5 else pure True
        if not ready then loop decoder current else do
            bytes <- B.hGetSome input 4096
            unless (B.null bytes) $ do
                let (events,next) = Stream.feed bytes decoder
                frontier <- foldM respond current [frame | Stream.Received _ frame <- events]
                loop next frontier
    advance pair@((sequence',configuration,registers,motion),timers)
        | not (timedPeer mode) = pure pair
        | otherwise = do
            now <- FixtureClock.sample
            position <- BufferedMotion.positionLaw (motionFor 1 motion)
            let high at = switchHigh (position at)
                (events,next) = Timers.advance high now timers
            state <- foldM event (sequence',configuration,registers,motion) events
            pure (state,next)
    event state@(sequence',configuration,registers,motion) = \case
        Timers.Stopped at group why -> do
            let attached = ConfigurationPeer.armedMotors group configuration
            (_,changed) <- right (ConfigurationPeer.execute [27,group,why] configuration)
            stopped <- foldM (stopMotor at) motion attached
            pure (sequence',changed,registers,stopped)
        Timers.Report group active why at -> do
            -- Lose active reports to exercise expiry, or inactive reports to
            -- force discovery of an earlier contact through the final Fire reply.
            unless (active && mode == "search-timeout" || not active && mode == "search-contact-unreported") $ do
                payload <- right (W.payload (B.concat (map (W.encodeWord32 W.NativeBits)
                    [29,group,if active then 1 else 0,why,C.wireValue (C.lowWord at)])))
                B.hPut output (W.encodeFrame (W.frame sequence' payload))
                hFlush output
            pure state
    respond prior frame = do
        (state@(expected,configuration,registers,motion),timers) <- advance prior
        let accepted = W.frameSequence frame == expected
            frontier = if accepted then W.nextSequence expected else expected
            body = W.payloadBytes (W.framePayload frame)
        (reply,next,extra,dropAck) <- if not accepted || B.null body then pure (W.emptyPayload,state,False,False) else do
            (tag,_) <- right (W.decodeInt32 body)
            case tag of
                1 -> do
                    (Identify.Request offset count,rest) <- right (Identify.decodeRequest body)
                    check "pipe peer receives exactly one identify command" (B.null rest)
                    encoded <- right (Identify.encodeResponse (Identify.Response offset
                        (B.take (fromIntegral count) (B.drop (fromIntegral offset) compressed))))
                    payload <- right (W.payload encoded)
                    pure (payload,state,False,False)
                7 -> do
                    check "UART exchange requires a configured object" (ConfigurationPeer.configuredUart 0 configuration)
                    (raw,changed) <- UARTPeer.interpret (Codec.bus 0) registers body
                    payload <- right (W.payload (UARTPeer.envelope (Codec.bus 0) raw))
                    pure (payload,(expected,configuration,changed,motion),True,False)
                12 | mode == "shutdown-on-clock" -> do
                    payload <- right (W.payload (B.concat (map (W.encodeWord32 W.NativeBits) [18,123,7])))
                    pure (payload,state,False,False)
                12 -> mapM_ BufferedMotion.verify motion >> clockReply True state body
                14 -> clockReply False state body
                16 -> do
                    (_,afterTag) <- right (W.decodeWord32 body)
                    (oid,rest) <- right (W.decodeWord32 afterTag)
                    check "position query names a configured stepper with no trailing fields"
                        (ConfigurationPeer.configuredStepper oid configuration && B.null rest)
                    when (maybe False (> 0) (ConfigurationPeer.triggerReason 3 configuration))
                        (BufferedMotion.requireHalted (motionFor oid motion))
                    at <- FixtureClock.sample
                    position <- BufferedMotion.positionAt at (motionFor oid motion)
                    let failReadback = mode == "search-readback-shutdown" || mode == "search-multi-readback-shutdown" && oid == 4
                        response = if failReadback && maybe False (> 0) (ConfigurationPeer.triggerReason 3 configuration)
                            then B.concat (map (W.encodeWord32 W.NativeBits) [18,123,7])
                            else W.encodeWord32 W.NativeBits 17 <> W.encodeWord32 W.NativeBits oid
                                <> W.encodeInt32 W.NativeBits position
                    payload <- right (W.payload response)
                    pure (payload,state,False,False)
                22 -> do
                    fields <- integers body
                    (raw,changed) <- right (ConfigurationPeer.execute fields configuration)
                    response <- integers raw
                    at <- FixtureClock.sample
                    position <- BufferedMotion.positionAt at (motionFor 1 motion)
                    observed <- case response of
                        [23,_,_,_,_] | mode == "probe-query-shutdown" -> pure [18,123,7]
                        [23,oid,_,_,_] -> pure [23,oid,if Timers.homing timers then 1 else 0,
                            C.wireValue (Timers.nextClock timers) + (if mode == "probe-invalid-evidence" then 120000000 else 0),
                            if switchHigh position then 1 else 0]
                        _ -> fail "invalid fixture endstop query response"
                    payload <- right (W.payload (B.concat (map (W.encodeWord32 W.NativeBits) observed)))
                    pure (payload,(expected,changed,registers,motion),False,False)
                27 -> do
                    fields <- integers body
                    group <- case fields of [27,oid,_] -> pure oid; _ -> fail "malformed trigger command"
                    let attached = ConfigurationPeer.armedMotors group configuration
                    check "cleanup disables the fixture endstop before firing"
                        (ConfigurationPeer.samplingGroup 2 configuration == Nothing)
                    when (contactPeer mode || mode == "search-renew") $
                        check "the connected motion received watchdog renewals" (Timers.renewals timers >= 2)
                    (raw,changed) <- right (ConfigurationPeer.execute fields configuration)
                    at <- FixtureClock.sample
                    stopped <- foldM (stopMotor at) motion attached
                    payload <- right (W.payload raw)
                    pure (payload,(expected,changed,registers,stopped),False,False)
                25 -> do
                    fields <- integers body
                    case fields of
                        [25,_,clock,period,_] | period /= 0 -> do
                            now <- FixtureClock.sample
                            check "fixture's reporting timer starts after setup"
                                (C.nearestRepresentative now (C.wireTick clock) > now)
                        _ -> pure ()
                    (raw,changed) <- right (ConfigurationPeer.execute fields configuration)
                    payload <- right (W.payload raw)
                    pure (payload,(expected,changed,registers,motion),False,False)
                _ | tag `elem` [21,26] -> do
                    fields <- integers body
                    let scheduled = case fields of
                            [21,_,clock,_,count,_,_,_,_] | count /= 0 -> Just clock
                            [26,_,clock] -> Just clock
                            _ -> Nothing
                    forM_ scheduled $ \clock -> do
                        now <- FixtureClock.sample
                        check "fixture's sampling and expiry timers are still in the future"
                            (C.nearestRepresentative now (C.wireTick clock) > now)
                    (raw,changed) <- right (ConfigurationPeer.execute fields configuration)
                    payload <- right (W.payload raw)
                    pure (payload,(expected,changed,registers,motion),False,False)
                _ | tag `elem` [-32,42,320] -> do
                    (_,afterTag) <- right (W.decodeInt32 body)
                    (oid,_) <- right (W.decodeWord32 afterTag)
                    check "motion requires the configured stepper" (ConfigurationPeer.configuredStepper oid configuration)
                    (changed,dropReply) <- BufferedMotion.accept (fromIntegral oid) body (motionFor oid motion)
                    pure (W.emptyPayload,(expected,configuration,registers,Map.insert oid changed motion),False,dropReply)
                _ -> do
                    fields <- integers body
                    (raw,changed) <- right (ConfigurationPeer.execute fields configuration)
                    payload <- right (W.payload raw)
                    pure (payload,(expected,changed,registers,motion),False,False)
        -- Separate writes exercise the real stream reader without requiring
        -- the OS to preserve write boundaries as read boundaries.
        unrelated <- right (W.payload (B.pack [10,3,99]))
        let triggered = accepted && case W.decodeInt32 body of Right (27,_) -> True; _ -> False
            -- A data response accepts the command; the following empty ACK
            -- supplies the distinct processed frontier after its handler returns.
            encoded = (if extra then W.encodeFrame (W.frame frontier unrelated) else B.empty)
                <> W.encodeFrame (W.frame frontier reply)
                <> (if triggered then W.encodeFrame (W.frame frontier W.emptyPayload) else B.empty)
        let (_,changedConfiguration,changedRegisters,changedMotion) = next
        now <- FixtureClock.sample
        nextTimers <- if timedPeer mode && accepted && case W.decodeInt32 body of
                Right (tag,_) -> tag `elem` [21,25,26,27]; _ -> False
            then do fields <- integers body; pure (Timers.command now fields timers)
            else pure timers
        unless dropAck $ do
            B.hPut output (B.take 2 encoded)
            B.hPut output (B.drop 2 encoded)
            hFlush output
        pure ((frontier,changedConfiguration,changedRegisters,changedMotion),nextTimers)
    clockReply full state body = do
        (_,rest) <- right (W.decodeWord32 body)
        check "clock query contains no trailing arguments" (B.null rest)
        -- Sample the explicitly nonnominal fixture clock during request execution.
        ticks <- C.tickCount <$> FixtureClock.sample
        let fields = if full then [13,fromInteger (ticks `div` 4294967296),fromInteger ticks]
                else [15,fromInteger ticks]
        payload <- right (W.payload (B.concat (map (W.encodeWord32 W.NativeBits) fields)))
        pure (payload,state,False,False)
    integers bytes | B.null bytes = pure []
                   | otherwise = do
                        (value,rest) <- right (W.decodeWord32 bytes)
                        (value :) <$> integers rest
