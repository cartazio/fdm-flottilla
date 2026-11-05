-- Author: Carter Schonwald
-- Expected to fail: a speed cannot be added to a length.
module MixedDimensions where
import Fleetholm.Mechanics
bad :: Quantity Length Double
bad = add (millimetres 10) (millimetresPerSecond 2)
