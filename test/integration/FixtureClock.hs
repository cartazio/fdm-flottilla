-- Known clock used only by the pipe peer and independent test assertions.
-- Author: Carter Schonwald
module FixtureClock (coordinate, sample) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics (inSeconds, seconds)
import GHC.Clock (getMonotonicTimeNSec)

-- The dictionary advertises 12 MHz. The fixture runs +25 ppm faster, within
-- the test's explicitly supplied +/-100 ppm band. Its epoch is also nonzero.
coordinate :: C.Instant C.Host -> C.TickPosition device
coordinate at = C.tickPosition (4294967296 + 12000300 * inSeconds (C.timeCoordinate at))

sample :: IO (C.Tick device)
sample = do
    nanos <- getMonotonicTimeNSec
    pure (C.floorTick (coordinate (C.hostTime (seconds (fromIntegral nanos / 1000000000)))))
