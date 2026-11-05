module ClockDeviceCoercion where

import Fleetholm.Clock qualified as C
import Data.Coerce (coerce)

data Primary
data Secondary

forge :: C.Tick Primary -> C.Tick Secondary
forge = coerce
