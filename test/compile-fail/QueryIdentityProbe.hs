{-# LANGUAGE CPP #-}
module QueryIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.StepperCommand qualified as S

data MotorA
data MotorB
data DeviceA
data DeviceB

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
#endif
