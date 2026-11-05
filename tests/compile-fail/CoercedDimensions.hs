-- Author: Carter Schonwald
-- Expected to fail: the dimension parameter has a nominal role.
module CoercedDimensions where
import Candidate.Mechanics
import Data.Coerce (coerce)
bad :: Quantity Speed Double -> Quantity Length Double
bad = coerce
