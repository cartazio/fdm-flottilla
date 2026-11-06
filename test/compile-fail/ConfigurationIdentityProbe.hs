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
#else
probe :: PWM.Output Axis Primary -> PWM.Output Axis Secondary
#endif
probe = coerce
