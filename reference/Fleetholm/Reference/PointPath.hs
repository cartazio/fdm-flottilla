{-# LANGUAGE RankNTypes, RoleAnnotations #-}
-- A point path in one Cartesian coordinate frame. Author: Carter Schonwald
-- Candidate boundary; not a general manifold or rigid-pose path API.
module Fleetholm.Reference.PointPath (Sample (..), Motion (..), sample, retime) where

import Fleetholm.Mechanics
import Fleetholm.Reference.Differentiation qualified as D
import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Reference.TimeLaw qualified as T
import Fleetholm.Vector (Vector3 (..))

-- The parameter is dimensionless, so both derivatives have length units.
-- They are vectors in the named coordinate frame, not additional points.
type role Sample nominal
data Sample frame = Sample
    { pointValue :: !(F.Point frame Double)
    , firstDerivative :: !(F.Vector frame Length Double)
    , secondDerivative :: !(F.Vector frame Length Double)
    } deriving (Eq, Show)

type role Motion nominal
data Motion frame = Motion
    { position :: !(F.Point frame Double)
    , velocity :: !(F.Vector frame Speed Double)
    , acceleration :: !(F.Vector frame Acceleration Double)
    } deriving (Eq, Show)

sample :: D.Method -> (forall a. Floating a => a -> F.Point frame a) -> Double -> Sample frame
sample method path s = case D.differentiate method (fmap inMillimetres . F.coordinates . path) s of
    D.Jet p dp ddp -> Sample (F.point (millimetres <$> p))
        (F.vector (millimetres <$> dp)) (F.vector (millimetres <$> ddp))

-- If a frame moves with the path, differentiate the whole relative expression
-- before retiming. Applying a static vector rotation cannot supply those terms.
retime :: T.ProgressRate -> T.ProgressAcceleration -> Sample frame -> Motion frame
retime rate accelerationRate (Sample p dp ddp) = Motion p
    (F.vector (T.lengthRate rate <$> F.components dp))
    (F.vector (zipV (T.lengthAcceleration rate accelerationRate) (F.components dp) (F.components ddp)))
  where
    zipV f (Vector3 a b c) (Vector3 x y z) = Vector3 (f a x) (f b y) (f c z)
