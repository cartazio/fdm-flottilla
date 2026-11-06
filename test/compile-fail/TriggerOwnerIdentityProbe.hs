{-# LANGUAGE CPP #-}
module TriggerOwnerIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Runtime.Klipper.Trigger qualified as T

data A
data B
data Link
data Device
data Sensor
data Event

#if PROBE == 0
identity :: T.Session Link Event Sensor Device () -> T.Session Link Event Sensor Device ()
identity = coerce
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
#endif
