{-# LANGUAGE RoleAnnotations #-}
-- Provisional interpretation of retained endstop sampling evidence.
-- Author: Carter Schonwald
module Fleetholm.Host.Klipper.Contact
    ( Contact, firstSampleTick, confirmationTick, locate, Problem (..) ) where

import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Clock qualified as C

type role Contact nominal nominal
data Contact sensor device = Contact !(C.Tick device) !(C.Tick device) deriving (Eq,Show)
firstSampleTick, confirmationTick :: Contact sensor device -> C.Tick device
firstSampleTick (Contact first _) = first
confirmationTick (Contact _ lastSample) = lastSample

data Problem device = NotEndstopHit !Bool !T.Reason
    | WindowTooShort !(C.TickRange device) !Integer
    | CounterResolution !(C.WireTick device) !(C.TickRange device) !(C.Resolution device)
    deriving (Eq,Show)

-- Caller establishes one exclusively owned sampling cycle: this input caused
-- the retained ENDSTOP_HIT, the query follows its stop, and no later matching
-- candidate or MCU reset has overwritten nextwake. Cleanup may disable sampling.
-- The supplied interval covers the scheduled samples in the continuing epoch:
-- e.g. activation start through a tracked upper clock bound at query delivery.
--
-- endstop_event stores candidate+rest in nextwake. Successful oversampling
-- leaves it intact, as does disable. Subtract modulo 2^32, then resolve against
-- the entire admissible window; never select a nearest epoch or use report time.
-- The live pin and homing flag are deliberately irrelevant to this history.
-- These are scheduled sampling coordinates, not measured mechanical contact
-- or actual callback times; firmware interrupt latency remains unmodeled.
locate :: C.TickRange device -> E.Sampling device -> T.Report event device
    -> Q.EndstopState sensor device -> Either (Problem device) (Contact sensor device)
locate window samples report observed
    | T.canTrigger report || T.triggerReason report /= T.endstopHit =
        Left (NotEndstopHit (T.canTrigger report) (T.triggerReason report))
    | otherwise = case C.tickRange (C.lowerTick window) latestFirst of
        Left _ -> Left (WindowTooShort window spanTicks)
        Right candidates -> case C.resolve candidates rawFirst of
            C.Unique first -> Right (Contact first (C.tick (C.tickCount first+spanTicks)))
            resolution -> Left (CounterResolution rawFirst candidates resolution)
  where
    spanTicks = E.confirmationTicks samples
    latestFirst = C.tick (C.tickCount (C.upperTick window)-spanTicks)
    rawFirst = C.wireTick (C.wireValue (Q.reportedNextClock observed)-E.restTicks samples)
