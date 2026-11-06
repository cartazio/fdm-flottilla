-- Author: Carter Schonwald
module TriggerAdmission (run) where

import Control.Monad (forM_,unless)
import Data.Either (isLeft)
import Fleetholm.Clock qualified as C
import Fleetholm.Host.Klipper.Trigger qualified as Host
import Fleetholm.Mechanics (seconds)
import Fleetholm.Runtime.ClockObservation qualified as O
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Trigger qualified as Trigger

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    slow <- right (C.rate 11998800)
    fast <- right (C.rate 12001200)
    band <- right (O.rateBand slow fast)
    let now = C.hostTime (seconds 0)
        deadline = C.hostTime (seconds (1/10))
        half = 2147483648
    -- Shift the same admission problem across a low-word wrap. Neither the
    -- answer nor the unwrapped initial expiry may change under translation.
    forM_ [0,4294960000,8589934592 :: Integer] $ \origin -> do
        observation <- right (O.observation now now (C.tickPosition (fromInteger origin + 1/2))
            (C.tickPosition (fromInteger origin + 3/2)))
        let tracked = Tracking.begin band observation
            latest = fromInteger origin + 3/2 + 12001200/10 :: Rational
        forM_ [floor latest,ceiling latest,origin+half-1200001,origin+half-1200000] $ \start -> do
            schedule <- right (Trigger.schedule (C.tick start) 360000 1200000)
            let expected = fromInteger start > latest && start+1200000-origin < half
            check "trigger admission agrees with the reachable counter endpoints"
                (not (isLeft (Host.admit now deadline tracked schedule)) == expected)
            check "schedule retains the unwrapped initial watchdog expiry"
                (Trigger.firstSample schedule == C.tick start
                    && Trigger.initialExpiry schedule == C.tick (start+1200000))
        schedule <- right (Trigger.schedule (C.tick (origin+2400000)) 360000 1200000)
        let finalTick = C.tick (origin+3600000)
            stopAt = Tracking.pastTick tracked finalTick
        reached <- right (Tracking.predict tracked stopAt)
        before <- right (Tracking.predict tracked (C.after (seconds (-1/12000000)) stopAt))
        check "search cutoff uses the slow clock bound and a strict integer successor"
            (C.floorTick (O.lower reached) > finalTick && C.floorTick (O.lower before) <= finalTick)
        check "a clock bound already beyond the search tick needs no extra wait"
            (Tracking.pastTick tracked (C.tick (origin-1)) == now)
        check "setup needs a future host budget" (isLeft (Host.admit now now tracked schedule))
        check "admission cannot predict before the tracker's anchor"
            (isLeft (Host.admit (C.hostTime (seconds (-1))) deadline tracked schedule))
    fixed <- right (C.rate 12000000)
    exactBand <- right (O.rateBand fixed fixed)
    observed <- right (O.observation now now (C.tickPosition 0) (C.tickPosition 0))
    equal <- right (Trigger.schedule (C.tick 1200000) 360000 1200000)
    check "a first sample equal to the deadline clock is rejected"
        (isLeft (Host.admit now deadline (Tracking.begin exactBand observed) equal))
    -- Even when the first report is inside the timer horizon, its initial
    -- expiry may not be. Fractional clock bounds must use the floor counter.
    fractional <- right (O.observation now now (C.tickPosition (1/2)) (C.tickPosition (1/2)))
    edge <- right (Trigger.schedule (C.tick (half-1200000)) 360000 1200000)
    check "fractional lower clock bounds do not admit a half-range timeout"
        (case Host.admit now deadline (Tracking.begin exactBand fractional) edge of
            Left faults -> any (\case Host.TimerHorizon _ _ -> True; _ -> False) faults
            Right _ -> False)
    putStrLn "trigger admission: reachable clocks, strict setup placement, expiry horizon, fractional counters and epoch translation passed"
