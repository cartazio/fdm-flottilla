{-# LANGUAGE CPP #-}
-- Author: Carter Schonwald
module ConfigurationIdentityProbe where
import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Backend.Klipper.TMCUART qualified as UART
import Fleetholm.Backend.Klipper.Pin qualified as Pin
import Fleetholm.Backend.Klipper.PWM qualified as PWM
import Fleetholm.Backend.Klipper.ADC qualified as ADC
import Fleetholm.Runtime.Klipper.ADC qualified as Acquisition
import Fleetholm.Host.Klipper.PWM qualified as Admission
data Primary
data Secondary
data Axis
data OtherAxis
#if PROBE == 0
probe :: Image.Binding Axis Primary -> Image.Binding Axis Primary
#elif PROBE == 1
probe :: Image.Binding Axis Primary -> Image.Binding OtherAxis Primary
#elif PROBE == 2
probe :: Image.Binding Axis Primary -> Image.Binding Axis Secondary
#elif PROBE == 3
probe :: Image.Build Primary () -> Image.Build Secondary ()
#elif PROBE == 4
probe :: Image.Image Primary () -> Image.Image Secondary ()
#elif PROBE == 5
probe :: Configure.Plan Primary -> Configure.Plan Secondary
#elif PROBE == 6
probe :: Signal.Selection Primary -> Signal.Selection Secondary
#elif PROBE == 7
probe :: UART.Bus Primary -> UART.Bus Secondary
#elif PROBE == 8
probe :: UART.Tags Primary -> UART.Tags Secondary
#elif PROBE == 9
probe :: UART.BitTime Primary -> UART.BitTime Secondary
#elif PROBE == 10
probe :: UART.SetupTag Primary -> UART.SetupTag Secondary
#elif PROBE == 11
probe :: Pin.Pin Primary -> Pin.Pin Secondary
#elif PROBE == 12
probe :: PWM.Parameters Primary -> PWM.Parameters Secondary
#elif PROBE == 13
probe :: PWM.Output Axis Primary -> PWM.Output OtherAxis Primary
#elif PROBE == 14
probe :: PWM.Output Axis Primary -> PWM.Output Axis Secondary
#elif PROBE == 15
probe :: ADC.Parameters Primary -> ADC.Parameters Secondary
#elif PROBE == 16
probe :: ADC.Input Axis Primary -> ADC.Input OtherAxis Primary
#elif PROBE == 17
probe :: ADC.Input Axis Primary -> ADC.Input Axis Secondary
#elif PROBE == 18
probe :: ADC.Sampling Axis Primary -> ADC.Sampling OtherAxis Primary
#elif PROBE == 19
probe :: ADC.Sampling Axis Primary -> ADC.Sampling Axis Secondary
#elif PROBE == 20
probe :: ADC.Report Axis Primary -> ADC.Report OtherAxis Primary
#elif PROBE == 21
probe :: ADC.Report Axis Primary -> ADC.Report Axis Secondary
#elif PROBE == 22
probe :: ADC.Observation Axis Primary -> ADC.Observation OtherAxis Primary
#elif PROBE == 23
probe :: ADC.Observation Axis Primary -> ADC.Observation Axis Secondary
#elif PROBE == 24
probe :: Acquisition.Session () Axis Primary () -> Acquisition.Session () OtherAxis Primary ()
#elif PROBE == 25
probe :: Acquisition.Session () Axis Primary () -> Acquisition.Session () Axis Secondary ()
#elif PROBE == 26
probe :: Acquisition.Session Primary Axis () () -> Acquisition.Session Secondary Axis () ()
#elif PROBE == 27
probe :: Admission.Stream Axis Primary -> Admission.Stream OtherAxis Primary
#elif PROBE == 28
probe :: Admission.Stream Axis Primary -> Admission.Stream Axis Secondary
#elif PROBE == 29
probe :: Admission.Update Primary Axis () -> Admission.Update Secondary Axis ()
#elif PROBE == 30
probe :: Admission.Update () Axis Primary -> Admission.Update () OtherAxis Primary
#else
probe :: Admission.Update () Axis Primary -> Admission.Update () Axis Secondary
#endif
probe = coerce
