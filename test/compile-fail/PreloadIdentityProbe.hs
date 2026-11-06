{-# LANGUAGE CPP #-}
module PreloadIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Mechanics (Length)

data MotorA
data MotorB
data DeviceA
data DeviceB

#if PROBE == 0
identity :: Preload.Batch DeviceA -> Preload.Batch DeviceA
identity = coerce
#elif PROBE == 1
wrongMotor :: Image.Binding MotorA DeviceA -> Host.Output Length () MotorB DeviceA -> Preload.Channel DeviceA
wrongMotor = Preload.channel
#elif PROBE == 2
wrongDevice :: Image.Binding MotorA DeviceA -> Host.Output Length () MotorA DeviceB -> Preload.Channel DeviceA
wrongDevice = Preload.channel
#elif PROBE == 3
wrongBatch :: Preload.Batch DeviceA -> Preload.Batch DeviceB
wrongBatch = coerce
#elif PROBE == 4
wrongChannel :: Preload.Channel DeviceA -> Preload.Channel DeviceB
wrongChannel = coerce
#endif
