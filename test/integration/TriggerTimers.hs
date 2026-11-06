-- Timer semantics for the pipe fixture's single trigger group and endstop.
-- Author: Carter Schonwald
module TriggerTimers (Timers, empty, command, Event (..), advance, nextWake, reason, renewals, homing, nextClock) where

import Data.Maybe (catMaybes)
import Data.List (minimumBy)
import Data.Ord (comparing)
import Data.Word (Word32)
import Fleetholm.Clock qualified as C

data Sampling device = Seeking !(C.Tick device)
    | Checking !(C.Tick device) !(C.Tick device) !Word32 deriving (Eq,Show)
data Endstop device = Endstop
    { phase :: !(Sampling device), sampleTicks :: !Word32, sampleCount :: !Word32
    , restTicks :: !Word32, pinHigh :: !Bool, target :: !Word32, hitReason :: !Word32 }
    deriving (Eq,Show)
data Timers device = Timers
    { group :: !Word32, active :: !Bool, stopReason :: !Word32, expiryReason :: !Word32
    , reporting :: !(Maybe (C.Tick device,Word32)), expiry :: !(Maybe (C.Tick device))
    , endstop :: !(Maybe (Endstop device)), renewals :: !Int
    , homingFlag :: !Bool, retainedNext :: !(C.WireTick device) } deriving (Eq,Show)
data Event device = Stopped !(C.Tick device) !Word32 !Word32
    | Report !Word32 !Bool !Word32 !(C.Tick device) deriving (Eq,Show)

empty :: Timers device
empty = Timers 0 False 0 0 Nothing Nothing Nothing 0 False (C.wireTick 0)
homing :: Timers device -> Bool
homing = homingFlag
nextClock :: Timers device -> C.WireTick device
nextClock = retainedNext
reason :: Timers device -> Maybe Word32
reason state = if active state then Nothing else Just (stopReason state)

-- Commands have already passed ConfigurationStartup's fixture-schema checks.
-- The embedding driver advances timers before applying each command, once only
-- after sequence acceptance. Admission supplies an unambiguous nearby epoch.
command :: C.Tick device -> [Word32] -> Timers device -> Timers device
command now fields state = case fields of
    [25,oid,clock,period,why] -> state {group=oid,active=True,stopReason=0,expiryReason=why,
        reporting=if period == 0 then Nothing else Just (liftClock clock,period),expiry=Nothing,renewals=0}
    [26,oid,clock] | oid == group state, active state -> state {expiry=Just (liftClock clock),
        renewals=renewals state + maybe 0 (const 1) (expiry state)}
    [27,oid,why] | oid == group state -> state {active=False,
        stopReason=if active state then why else stopReason state,reporting=Nothing,expiry=Nothing}
    [21,_,_,_,0,_,_,_,_] -> state {endstop=Nothing,homingFlag=False}
    [21,_,clock,period,count,rest,high,oid,why] -> state {homingFlag=True,endstop=Just
        (Endstop (Seeking (liftClock clock)) period count rest (high /= 0) oid why)}
    _ -> state
  where liftClock = C.nearestRepresentative now . C.wireTick

samplingAt :: Sampling device -> C.Tick device
samplingAt (Seeking at) = at
samplingAt (Checking at _ _) = at
data Callback device = Expire | Sample !(Endstop device) | ReportTimer !Word32
nextTimer :: Timers device -> Maybe (C.Tick device,Callback device)
nextTimer state = case catMaybes
        [ (,Expire) <$> expiry state
        , (\sensor -> (samplingAt (phase sensor),Sample sensor)) <$> endstop state
        , (\(at,period) -> (at,ReportTimer period)) <$> reporting state ] of
    [] -> Nothing; timers -> Just (minimumBy (comparing fst) timers)
nextWake :: Timers device -> Maybe (C.Tick device)
nextWake = fmap fst . nextTimer
later :: C.Tick device -> Word32 -> C.Tick device
later at ticks = C.tick (C.tickCount at + toInteger ticks)

-- Timer callbacks run at their virtual MCU coordinates. The task that reports
-- their effects runs at 'now', coalescing report wakeups like TSF_REPORT. Thus a
-- Stopped coordinate and a Report coordinate generally differ. Ties use expiry,
-- then sampling, then reporting; witnesses do not rely on a hardware tie order.
advance :: (C.Tick device -> Bool) -> C.Tick device -> Timers device -> ([Event device],Timers device)
advance gpio now = loop [] False
  where
    loop stops reportPending state = case nextTimer state of
        Just (at,callback) | at <= now ->
            let (event,wake,next) = step at callback state
            in loop (maybe stops (:stops) event) (reportPending || wake) next
        _ -> (reverse stops ++ [Report (group state) (active state) (stopReason state) now | reportPending],state)
    step at Expire state = fire at (expiryReason state) state {expiry=Nothing}
    step at (Sample sensor) state = sample at sensor state
    step at (ReportTimer period) state = (Nothing,True,state {reporting=Just (later at period,period)})
    fire at why state
        | active state = (Just (Stopped at (group state) why),True,state {active=False,stopReason=why})
        | otherwise = (Nothing,False,state)
    sample at sensor prior =
        let (retry,remaining) = case phase sensor of
                Seeking _ -> (later at (restTicks sensor),sampleCount sensor)
                Checking _ restart count -> (restart,count)
            matched = gpio at == pinHigh sensor
            -- Firmware writes nextwake on a new matching candidate. A failed
            -- oversample, successful trigger, disable or rearm does not erase it.
            state = case phase sensor of
                Seeking _ | matched -> prior {retainedNext=C.lowWord retry}
                _ -> prior
            keep sampling = (Nothing,False,state {endstop=Just sensor {phase=sampling}})
        in if not matched then keep (Seeking retry)
           else if remaining == 1 then
               if target sensor == group state then fire at (hitReason sensor) state {endstop=Nothing}
               else (Nothing,False,state {endstop=Nothing})
           else keep (Checking (later at (sampleTicks sensor)) retry (remaining-1))
