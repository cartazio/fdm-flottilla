{-# LANGUAGE CPP #-}
module QueryIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Clock qualified as C
import Data.ByteString (ByteString)

data MotorA
data MotorB
data DeviceA
data DeviceB
data SensorA
data SensorB

#if PROBE == 0
identity :: Q.Position MotorA DeviceA -> Q.Position MotorA DeviceA
identity = coerce
triggerIdentity :: T.Report SensorA DeviceA -> T.Report SensorA DeviceA
triggerIdentity = coerce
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
#elif PROBE == 9
wrongGroup :: T.Group SensorA DeviceA -> T.Group SensorB DeviceA
wrongGroup = coerce
#elif PROBE == 10
wrongGroupDevice :: T.Group SensorA DeviceA -> T.Group SensorA DeviceB
wrongGroupDevice = coerce
#elif PROBE == 11
wrongReport :: T.Report SensorA DeviceA -> T.Report SensorB DeviceA
wrongReport = coerce
#elif PROBE == 12
wrongReportDevice :: T.Report SensorA DeviceA -> T.Report SensorA DeviceB
wrongReportDevice = coerce
#elif PROBE == 13
wrongMotorDevice :: T.Tags DeviceA -> T.Group SensorA DeviceA -> S.ObjectId MotorA DeviceB -> ByteString
wrongMotorDevice = T.encodeStop
#elif PROBE == 14
wrongSampling :: E.Sampling DeviceA -> E.Sampling DeviceB
wrongSampling = coerce
#elif PROBE == 15
wrongArm :: E.SetupTags DeviceA -> E.Input SensorA DeviceA -> C.WireTick DeviceA
    -> E.Sampling DeviceA -> T.Group SensorA DeviceB -> T.Reason -> ByteString
wrongArm = E.encodeArm
#endif
