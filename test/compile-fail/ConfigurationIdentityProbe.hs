{-# LANGUAGE CPP #-}
-- Author: Carter Schonwald
module ConfigurationIdentityProbe where
import Data.Coerce (coerce)
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Runtime.Klipper.Configure qualified as Configure
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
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
#else
probe :: Signal.Selection Primary -> Signal.Selection Secondary
#endif
probe = coerce
