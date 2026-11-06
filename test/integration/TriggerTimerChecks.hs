-- Independent timer-fixture checks, including counter rollover.
-- Author: Carter Schonwald
module TriggerTimerChecks (run) where

import Control.Monad (forM_,unless)
import Fleetholm.Clock qualified as C
import TriggerTimers qualified as T

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

run :: IO ()
run = forM_ [0,4294967250,8589934592] $ \epoch -> do
    let at offset = C.tick (epoch+offset)
        low offset = C.wireValue (C.lowWord (at offset))
        started = T.command (at 0) [25,3,low 100,50,4] T.empty
        leased = T.command (at 0) [26,3,low 300] started
        armed = T.command (at 0) [21,2,low 100,10,3,100,0,3,1] leased
        stops events = [(clock,group,why) | T.Stopped clock group why <- events]
        (early,waiting) = T.advance (const False) (at 119) armed
        (hit,stopped) = T.advance (const False) (at 120) waiting
    check "contact needs all three samples" (null (stops early) && stops hit == [(at 120,3,1)])
    check "nextwake retains the successful candidate plus rest, not the last sample or report clock"
        (T.nextClock stopped == C.lowWord (at 200) && T.homing stopped)
    let disabled = T.command (at 121) [21,2,0,0,0,0,0,0,0] stopped
        rearmed = T.command (at 122) [21,2,low 500,10,3,100,0,3,1] disabled
    check "disable clears the flag while retaining nextwake; rearm is not a new candidate"
        (not (T.homing disabled) && T.nextClock disabled == C.lowWord (at 200)
            && T.homing rearmed && T.nextClock rearmed == C.lowWord (at 200))
    let (later,cleaned) = T.advance (const False) (at 400)
            (T.command (at 121) [27,3,2] stopped)
    check "explicit cleanup cannot refire or replace a sampled stop" (null (stops later) && T.reason cleaned == Just 1)
    let (lateReport,_) = T.advance (const False) (at 400) armed
    check "expiry after contact preserves its reason, and report time is not contact time"
        (stops lateReport == [(at 120,3,1)]
            && [clock | T.Report 3 False 1 clock <- lateReport] == [at 400])
    let bouncing clock = clock == at 110
        (bounced,afterBounce) = T.advance bouncing (at 220) armed
    check "failed oversample restarts at the candidate's rest deadline"
        (stops bounced == [(at 220,3,1)])
    check "a later matching candidate replaces the retained nextwake"
        (T.nextClock afterBounce == C.lowWord (at 300))
    let (expired,_) = T.advance (const True) (at 300) armed
    check "missing renewals stop at the programmed expiry" (stops expired == [(at 300,3,4)])
    let (_,beforeRenewal) = T.advance (const True) (at 250) armed
        renewed = T.command (at 250) [26,3,low 500] beforeRenewal
        (pastOriginal,live) = T.advance (const True) (at 400) renewed
        (pastRenewed,_) = T.advance (const True) (at 500) live
    check "renewal replaces rather than adds an expiry timer"
        (null (stops pastOriginal) && stops pastRenewed == [(at 500,3,4)] && T.renewals renewed == 1)
    let (coalesced,_) = T.advance (const True) (at 260) armed
    check "late report task samples the current clock and coalesces timer wakes"
        ([clock | T.Report _ True 0 clock <- coalesced] == [at 260])
    -- Partitioning host observation time cannot change a timer's stop instant.
    forM_ [101,119,120,121,199,250,299,300] $ \split -> do
        let (prefix,middle) = T.advance (const True) (at split) armed
            (suffix,_) = T.advance (const True) (at 400) middle
            (whole,_) = T.advance (const True) (at 400) armed
        check "timer stopping is independent of observation partition"
            (stops (prefix++suffix) == stops whole)
