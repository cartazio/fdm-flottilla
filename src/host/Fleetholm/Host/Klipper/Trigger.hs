-- Clock admission for a trigger activation on an established MCU connection.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Trigger (admit, TimingProblem (..), begin, StartProblem (..)) where

import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockObservation qualified as O
import Fleetholm.Runtime.ClockTracking qualified as Tracking
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Trigger qualified as Trigger

data TimingProblem device = DeadlineNotFuture !(C.Instant C.Host) !(C.Instant C.Host)
    | Clock !(Tracking.Problem device)
    | SampleNotAfterDeadline !(C.Tick device) !(O.Bounds device)
    | TimerHorizon !(C.Tick device) !(O.Bounds device) deriving (Eq,Show)
data StartProblem link device = Timing !(NonEmpty (TimingProblem device))
    | Activation !(Trigger.StartProblem link) deriving (Eq,Show)

-- Admit the initial report, sampling and expiry timers for any dispatch in
-- [now,setupBy). This uses the caller's continuing epoch and rate-band evidence.
-- The expiry is later than the first report/sample, so checking the latest
-- deadline endpoint and the earliest counter suffices for all three timers.
-- This does not establish transmission latency or timely subsequent renewals.
admit :: C.Instant C.Host -> C.Instant C.Host -> Tracking.Tracker device -> Trigger.Schedule device
    -> Either (NonEmpty (TimingProblem device)) ()
admit now setupBy tracked schedule
    | setupBy <= now = Left (DeadlineNotFuture now setupBy :| [])
    | otherwise = do
        current <- first ((:| []) . Clock) (Tracking.predict tracked now)
        latest <- first ((:| []) . Clock) (Tracking.predict tracked setupBy)
        let sample = Trigger.firstSample schedule
            expiry = Trigger.initialExpiry schedule
            earliestCounter = C.tickCount (C.floorTick (O.lower current))
            faults = [SampleNotAfterDeadline sample latest
                     | fromInteger (C.tickCount sample) <= C.tickCoordinate (O.upper latest)]
                ++ [TimerHorizon expiry current | C.tickCount expiry-earliestCounter >= 2147483648]
        case faults of [] -> Right (); problem:rest -> Left (problem :| rest)

-- The operation enforces setupBy until arming is processed and local writes
-- settle. A missed budget retains the failed owner, not a cleanup certificate.
-- Configured object ownership, sampling periods and motion ordering remain
-- caller contracts; admission here concerns the three initial absolute timers.
begin :: Trigger.Plan event sensor device -> a -> C.Instant C.Host -> C.Instant C.Host
    -> C.Instant C.Host -> Tracking.Tracker device -> Connection.Session link device a
    -> Either (StartProblem link device) (Trigger.Session link event sensor device a)
begin plan metadata now setupBy expires tracked connection = do
    first Timing (admit now setupBy tracked (Trigger.timing plan))
    first Activation (Trigger.begin plan metadata now setupBy expires connection)
