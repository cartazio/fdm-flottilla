{-# LANGUAGE CPP #-}
module TriggerOwnerIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Runtime.Klipper.Trigger qualified as T
import Fleetholm.Runtime.Klipper.Trigger.Protocol qualified as P

data A
data B
data Link
data Device
data Sensor
data Event

#if PROBE == 0
identity :: T.Session Link Event Sensor Device () -> T.Session Link Event Sensor Device ()
identity = coerce
receiptIdentity :: P.Ticket Event Device -> P.Ticket Event Device
receiptIdentity = coerce
#elif PROBE == 1
wrongMotorDevice :: T.Motor A -> T.Motor B
wrongMotorDevice = coerce
#elif PROBE == 2
wrongScheduleDevice :: T.Schedule A -> T.Schedule B
wrongScheduleDevice = coerce
#elif PROBE == 3
wrongGroup :: T.Session Link A Sensor Device () -> T.Session Link B Sensor Device ()
wrongGroup = coerce
#elif PROBE == 4
wrongInput :: T.Session Link Event A Device () -> T.Session Link Event B Device ()
wrongInput = coerce
#elif PROBE == 5
wrongDevice :: T.Session Link Event Sensor A () -> T.Session Link Event Sensor B ()
wrongDevice = coerce
#elif PROBE == 6
wrongLink :: T.Session A Event Sensor Device () -> T.Session B Event Sensor Device ()
wrongLink = coerce
#elif PROBE == 7
wrongReceiptGroup :: P.Ticket A Device -> P.Ticket B Device
wrongReceiptGroup = coerce
#elif PROBE == 8
wrongReceiptDevice :: P.Ticket Event A -> P.Ticket Event B
wrongReceiptDevice = coerce
#elif PROBE == 9
wrongBatchDevice :: P.Batch Event A -> P.Batch Event B
wrongBatchDevice = coerce
#elif PROBE == 10
wrongProtocolDevice :: P.State Event Sensor A -> P.State Event Sensor B
wrongProtocolDevice = coerce
#endif
