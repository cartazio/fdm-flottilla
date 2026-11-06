{-# LANGUAGE CPP #-}
module PreloadIdentityProbe where

import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Klipper.Preload qualified as Preload
import Fleetholm.Host.Klipper.Search qualified as Search
import Fleetholm.Host.Klipper.Position qualified as Position
import Fleetholm.Host.Klipper.Contact qualified as Contact
import Fleetholm.Host.Klipper.Probe qualified as Probe
import Fleetholm.Motion.StepProgress qualified as Progress
import Fleetholm.Host.Klipper.MoveReservations qualified as Moves
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (Length)

data MotorA
data MotorB
data DeviceA
data DeviceB
data SensorA
data SensorB
data PoolA
data PoolB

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
#elif PROBE == 5
forgedOutput :: Host.Output Length () MotorA DeviceA -> Host.Output Length () MotorA DeviceA
forgedOutput output = output { Host.endTick = C.tick 0 }
#elif PROBE == 6
forgedBatch :: Preload.Batch DeviceA -> Preload.Batch DeviceA
forgedBatch batch = batch { Preload.endTick = C.tick 0 }
#elif PROBE == 7
wrongCounters :: Search.Counters DeviceA -> Search.Counters DeviceB
wrongCounters = coerce
#elif PROBE == 8
forgedObjects :: Preload.Batch DeviceA -> Preload.Batch DeviceA
forgedObjects batch = batch { Preload.objects = undefined }
#elif PROBE == 9
wrongExpectedDevice :: Position.Expected MotorA DeviceA -> Position.Expected MotorA DeviceB
wrongExpectedDevice = coerce
#elif PROBE == 10
wrongExpectedMotor :: Position.Expected MotorA DeviceA -> Position.Expected MotorB DeviceA
wrongExpectedMotor = coerce
#elif PROBE == 11
wrongContactSensor :: Contact.Contact SensorA DeviceA -> Contact.Contact SensorB DeviceA
wrongContactSensor = coerce
#elif PROBE == 12
wrongContactDevice :: Contact.Contact SensorA DeviceA -> Contact.Contact SensorA DeviceB
wrongContactDevice = coerce
#elif PROBE == 13
forgedContact :: Contact.Contact SensorA DeviceA -> Contact.Contact SensorA DeviceA
forgedContact contact = contact { Contact.firstSampleTick = C.tick 0 }
#elif PROBE == 14
wrongObservationSensor :: Probe.Observation SensorA DeviceA -> Probe.Observation SensorB DeviceA
wrongObservationSensor = coerce
#elif PROBE == 15
wrongObservationDevice :: Probe.Observation SensorA DeviceA -> Probe.Observation SensorA DeviceB
wrongObservationDevice = coerce
#elif PROBE == 16
forgedObservation :: Probe.Observation SensorA DeviceA -> Probe.Observation SensorA DeviceA
forgedObservation observation = observation { Probe.endstopReadback = undefined }
#elif PROBE == 17
wrongProgressDevice :: Progress.Progress MotorA DeviceA -> Progress.Progress MotorA DeviceB
wrongProgressDevice = coerce
#elif PROBE == 18
wrongProgressMotor :: Progress.Progress MotorA DeviceA -> Progress.Progress MotorB DeviceA
wrongProgressMotor = coerce
#elif PROBE == 19
wrongMovePool :: Moves.Stream PoolA MotorA DeviceA -> Moves.Stream PoolB MotorA DeviceA
wrongMovePool = coerce
#elif PROBE == 20
wrongMoveMotor :: Moves.Stream PoolA MotorA DeviceA -> Moves.Stream PoolA MotorB DeviceA
wrongMoveMotor = coerce
#elif PROBE == 21
wrongMoveDevice :: Moves.Stream PoolA MotorA DeviceA -> Moves.Stream PoolA MotorA DeviceB
wrongMoveDevice = coerce
#endif
