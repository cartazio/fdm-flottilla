{-# LANGUAGE CPP #-}
module QueryIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as S

data MotorA
data MotorB
data DeviceA
data DeviceB
data SensorA
data SensorB

#if PROBE == 0
identity :: Q.Position MotorA DeviceA -> Q.Position MotorA DeviceA
identity = coerce
#elif PROBE == 1
wrongMotor :: Q.Position MotorA DeviceA -> Q.Position MotorB DeviceA
wrongMotor = coerce
#elif PROBE == 2
wrongDevice :: Q.Position MotorA DeviceA -> Q.Position MotorA DeviceB
wrongDevice = coerce
#elif PROBE == 3
wrongResult :: Q.Query DeviceA (Q.Position MotorB DeviceA)
wrongResult = Q.StepperPosition (S.objectId 1 :: S.ObjectId MotorA DeviceA)
#elif PROBE == 4
wrongSensor :: E.Input SensorA DeviceA -> E.Input SensorB DeviceA
wrongSensor = coerce
#elif PROBE == 5
wrongInputDevice :: E.Input SensorA DeviceA -> E.Input SensorA DeviceB
wrongInputDevice = coerce
#elif PROBE == 6
wrongObservedSensor :: Q.EndstopState SensorA DeviceA -> Q.EndstopState SensorB DeviceA
wrongObservedSensor = coerce
#elif PROBE == 7
wrongObservedDevice :: Q.EndstopState SensorA DeviceA -> Q.EndstopState SensorA DeviceB
wrongObservedDevice = coerce
#elif PROBE == 8
wrongEndstopResult :: Q.Query DeviceA (Q.EndstopState SensorB DeviceA)
wrongEndstopResult = Q.Endstop (E.input 1 :: E.Input SensorA DeviceA)
#endif
