-- Provisional I/O runners for the existing serial protocol owners.
-- Author: Carter Schonwald
module Fleetholm.Runtime.Klipper.Run
    ( Options (..), Outcome (..), Problem (..), identify, configure, uart, query, publish, trigger, acquire
    , Handlers (..), ReactionProblem (..), reactive ) where

import Control.Exception (IOException)
import Control.Monad (foldM)
import Data.ByteString (ByteString)
import Data.Maybe (catMaybes)
import Fleetholm.Backend.Klipper.Dictionary (Dictionary)
import Fleetholm.Backend.Klipper.ADC qualified as ADCCodec
import Fleetholm.Runtime.Klipper.ADC qualified as ADC
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Klipper.Publish qualified as Publish
import Fleetholm.Runtime.Klipper.Trigger qualified as Trigger
import Fleetholm.Backend.Klipper.Trigger qualified as TriggerCodec
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Runtime.Klipper.UART qualified as UART
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay
import Fleetholm.Runtime.Transport.Handle qualified as Port

-- The runner deadline bounds waiting for I/O, including a write callback after
-- the protocol has its answer. It does not replace the owner's protocol deadline
-- or bound caller-supplied notice handlers. Both deadlines are exclusive.
data Options = Options
    { deadline :: !(C.Instant C.Host), replayMode :: !Replay.Mode } deriving (Eq,Show)
data Outcome state fault value = Completed value state | Stopped !(Problem fault) state
    deriving (Show)
data Problem fault = Protocol !fault | Submission !Port.SubmitProblem
    | EndOfInput | ReadFailure !IOException | WriteFailure !IOException !(Maybe fault)
    | Expired !(C.Instant C.Host) deriving (Show)

-- Failure retains the actual owner, including submitted work. There is no
-- rollback or implicit retry of an uncertain operation. A returned state remains
-- tied to this transport scope; it cannot be transferred to a new connection.
identify :: Options -> (Connection.Notice link a -> Port.Transport link ())
    -> Connection.Session link device a
    -> Port.Transport link (Outcome (Connection.Session link device a) (Connection.Problem link) Dictionary)
identify = drive Owner
    { inspect = \state -> case Connection.failure state of
        Just problem -> Left (Connection.Unavailable problem)
        Nothing -> Right $ if Connection.inFlight state == 0 && not (Connection.writePending state)
            then Connection.dictionary state else Nothing
    , wake = Connection.nextWake
    , service = \at mode state -> Connection.run state (Connection.service at mode)
    , receive = \at bytes state -> Connection.run state (Connection.receive at bytes)
    , complete = \at token outcome state -> Connection.run state (Connection.complete at token outcome)
    }

configure :: Options -> (Connection.Notice link (Either Configure.Attempt a) -> Port.Transport link ())
    -> Configure.Session link device a
    -> Port.Transport link (Outcome (Configure.Session link device a) (Configure.Problem link) Configure.Established)
configure = drive Owner
    { inspect = \state -> case Configure.failure state of
        Just problem -> Left (Configure.Configuration problem)
        Nothing -> Right $ case Configure.release state of
            Just connection | not (Connection.writePending connection) -> Configure.result state
            _ -> Nothing
    , wake = Configure.nextWake
    , service = \at mode state -> Configure.run state (Configure.service at mode)
    , receive = \at bytes state -> Configure.run state (Configure.receive at bytes)
    , complete = \at token outcome state -> Configure.run state (Configure.complete at token outcome)
    }

uart :: Options -> (Connection.Notice link a -> Port.Transport link ())
    -> UART.Session link device a
    -> Port.Transport link (Outcome (UART.Session link device a) (UART.Problem link) ByteString)
uart = drive Owner
    { inspect = \state -> case UART.failure state of
        Just problem -> Left (UART.Exchange problem)
        Nothing -> Right (UART.result state)
    , wake = UART.nextWake
    , service = \at mode state -> UART.run state (UART.service at mode)
    , receive = \at bytes state -> UART.run state (UART.receive at bytes)
    , complete = \at token outcome state -> UART.run state (UART.complete at token outcome)
    }

query :: Options -> (Connection.Notice link a -> Port.Transport link ())
    -> Query.Session link device a value
    -> Port.Transport link (Outcome (Query.Session link device a value) (Query.Problem link) (Query.Sample value))
query = drive Owner
    { inspect = \state -> case Query.failure state of
        Just problem -> Left (Query.Exchange problem)
        Nothing -> Right (Query.result state)
    , wake = Query.nextWake
    , service = \at mode state -> Query.run state (Query.service at mode)
    , receive = \at bytes state -> Query.run state (Query.receive at bytes)
    , complete = \at token outcome state -> Query.run state (Query.complete at token outcome)
    }

publish :: Options -> (Connection.Notice link a -> Port.Transport link ())
    -> Publish.Session link device a
    -> Port.Transport link (Outcome (Publish.Session link device a) (Publish.Problem link) ())
publish = drive Owner
    { inspect = \state -> maybe (Right (Publish.result state)) Left (Publish.failure state)
    , wake = Publish.nextWake
    , service = \at mode state -> Publish.run state (Publish.service at mode)
    , receive = \at bytes state -> Publish.run state (Publish.receive at bytes)
    , complete = \at token outcome state -> Publish.run state (Publish.complete at token outcome)
    }

trigger :: Options -> (Connection.Notice link a -> Port.Transport link ())
    -> Trigger.Session link event sensor device a
    -> Port.Transport link (Outcome (Trigger.Session link event sensor device a) (Trigger.Problem link) (TriggerCodec.Report event device))
trigger = drive Owner
    { inspect = \state -> maybe (Right (Trigger.result state)) Left (Trigger.failure state)
    , wake = Trigger.nextWake
    , service = \at mode state -> Trigger.run state (Trigger.service at mode)
    , receive = \at bytes state -> Trigger.run state (Trigger.receive at bytes)
    , complete = \at token outcome state -> Trigger.run state (Trigger.complete at token outcome)
    }

-- Private factoring of the existing state machines. These are ordinary
-- transition functions, not a language of runtime effects or a public framework.
data Owner link state fault notice value = Owner
    { inspect :: state -> Either fault (Maybe value)
    , wake :: state -> Maybe (C.Instant C.Host)
    , service :: C.Instant C.Host -> Replay.Mode -> state -> (Either fault (Link.Decision link),state)
    , receive :: C.Instant C.Host -> ByteString -> state -> (Either fault [notice],state)
    , complete :: C.Instant C.Host -> Link.WriteId link -> Link.Completion -> state -> (Either fault (),state)
    }

-- Provisional composition using ordinary Haskell actions in Publish.Control.
-- One publisher owns all writes, replay and credit. Application state owns
-- semantic admission, response routing and its bounded retention policy.
-- Handlers may append admitted commands; they must not call service/receive/
-- complete themselves or remove work that other components still account for.
data Handlers link device a state fault = Handlers
    { onTime :: C.Instant C.Host -> state -> Publish.Control link device a state
    , onNotice :: C.Instant C.Host -> Connection.Notice link a -> state -> Publish.Control link device a state
    , applicationWake :: state -> Maybe (C.Instant C.Host)
    , applicationResult :: state -> Either fault Bool }
data ReactionProblem link fault = PublicationFailed !(Publish.Problem link) | ApplicationFailed !fault deriving (Eq,Show)

-- Quiescent publication does not terminate an active application. Conversely,
-- application completion still drains admitted work under the chosen publisher
-- criterion; neither criterion claims execution of scheduled motion is complete.
reactive :: Handlers link device a state fault -> Options
    -> (Connection.Notice link a -> Port.Transport link ())
    -> state -> Publish.Session link device a
    -> Port.Transport link (Outcome (state,Publish.Session link device a) (ReactionProblem link fault) ())
reactive handlers options notify state publisher = drive owner options notify (state,publisher)
  where
    owner = Owner
        { inspect = \(application,publication) -> case Publish.failure publication of
            Just problem -> Left (PublicationFailed problem)
            Nothing -> case applicationResult handlers application of
                Left problem -> Left (ApplicationFailed problem)
                Right done -> Right (if done then Publish.result publication else Nothing)
        , wake = \(application,publication) -> case catMaybes [applicationWake handlers application,Publish.nextWake publication] of
            [] -> Nothing
            wakes -> Just (minimum wakes)
        , service = \at mode (application,publication) ->
            let (advanced,observed) = Publish.run publication (Publish.advance at)
            in case advanced of
                Left problem -> (Left (PublicationFailed problem),(application,observed))
                Right () ->
                    let (updated,prepared) = Publish.run observed (onTime handlers at application)
                    in case applicationResult handlers updated of
                        Left problem -> (Left (ApplicationFailed problem),(updated,prepared))
                        Right _ -> let (decision,next) = Publish.run prepared (Publish.service at mode)
                            in (either (Left . PublicationFailed) Right decision,(updated,next))
        , receive = \at bytes (application,publication) ->
            let (received,observed) = Publish.run publication (Publish.receive at bytes)
            in case received of
                Left problem -> (Left (PublicationFailed problem),(application,observed))
                Right notices ->
                    let (updated,next) = Publish.run observed (foldM (flip (onNotice handlers at)) application notices)
                    in (Right notices,(updated,next))
        , complete = \at token completion (application,publication) ->
            let (settled,next) = Publish.run publication (Publish.complete at token completion)
            in (either (Left . PublicationFailed) Right settled,(application,next)) }

-- An exclusive acquisition scope, not a second connection writer. A sample
-- callback can request an orderly stop; returning from a failed/expired scope
-- does not assert that firmware sampling stopped. Callbacks must be bounded.
acquire :: Options -> (Connection.Notice link a -> Port.Transport link ())
    -> (ADCCodec.Report sensor device -> Port.Transport link ADC.Flow)
    -> ADC.Session link sensor device a
    -> Port.Transport link (Outcome (ADC.Session link sensor device a) (ADC.Problem link) ())
acquire options notify sample = driveWith owner options observe
  where
    owner = Owner
        { inspect = \state -> maybe (Right (ADC.result state)) Left (ADC.failure state)
        , wake = ADC.nextWake
        , service = \at mode state -> ADC.run state (ADC.service at mode)
        , receive = \at bytes state -> ADC.run state (ADC.receive at bytes)
        , complete = \at token outcome state -> ADC.run state (ADC.complete at token outcome) }
    observe (ADC.ConnectionNotice notice) state = notify notice >> pure state
    observe (ADC.Sample report) state = do
        flow <- sample report
        pure (case flow of ADC.Continue -> state; ADC.StopSampling -> snd (ADC.run state ADC.requestStop))

drive :: Owner link state fault notice value -> Options -> (notice -> Port.Transport link ())
    -> state -> Port.Transport link (Outcome state fault value)
drive owner options notify = driveWith owner options (\notice state -> notify notice >> pure state)

driveWith :: Owner link state fault notice value -> Options
    -> (notice -> state -> Port.Transport link state) -> state -> Port.Transport link (Outcome state fault value)
driveWith owner options notify = loop
  where
    loop state = do
        at <- Port.now
        case inspect owner state of
            Left problem -> pure (Stopped (Protocol problem) state)
            Right _ | at >= deadline options -> pure (Stopped (Expired (deadline options)) state)
            Right (Just value) -> pure (Completed value state)
            Right Nothing -> case service owner at (replayMode options) state of
                (Left problem,next) -> pure (Stopped (Protocol problem) next)
                (Right decision,next) -> case decision of
                    Link.Emit output -> do
                        submitted <- Port.submit output
                        case submitted of
                            Left problem -> pure (Stopped (Submission problem) next)
                            Right () -> await Nothing next
                    Link.WaitUntil time -> awaitIfNeeded (Just time) next
                    _ -> awaitIfNeeded Nothing next
    -- A timer handler can finish without emitting or receiving anything. Recheck
    -- after service rather than waiting for unrelated IO or the outer deadline.
    awaitIfNeeded extra state = case inspect owner state of
        Right Nothing -> await extra state
        _ -> loop state
    await extra state = do
        let expires = minimum (deadline options : catMaybes [extra,wake owner state])
        (at,event) <- Port.next (Just expires)
        -- Dequeued input/completions must be applied even if delivered late:
        -- otherwise the retained owner would lose an event already consumed.
        case event of
            Port.Input bytes -> case receive owner at bytes state of
                (Left problem,next) -> pure (Stopped (Protocol problem) next)
                (Right notices,next) -> foldM (flip notify) next notices >>= loop
            Port.Submitted token -> case complete owner at token Link.Submitted state of
                (Left problem,next) -> pure (Stopped (Protocol problem) next)
                (Right (),next) -> loop next
            Port.WriteFailed token problem ->
                let (settled,next) = complete owner at token Link.Failed state
                in pure (Stopped (WriteFailure problem (either Just (const Nothing) settled)) next)
            Port.ReadFailed problem -> pure (Stopped (ReadFailure problem) state)
            Port.Closed -> pure (Stopped EndOfInput state)
            Port.Wake -> loop state
