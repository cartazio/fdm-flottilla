-- Shared numerical workload, not a machine configuration. Author: Carter Schonwald
module HeadFixture (angles, tip, configuration, path, framePath, fixedTipSlides) where

import Fleetholm.Mechanics
import Fleetholm.Reference.HeadFunction qualified as A
import Fleetholm.Reference.HeadKinematics qualified as K
import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Vector (Vector3 (..))

angles :: Double -> K.Jet (Vector3 (K.Angle Double))
angles s = fmap (fmap K.radians) $ K.Jet
    (Vector3 (0.2+0.3*s+0.1*s*s) (-0.4+0.6*s-0.2*s*s) (0.7-0.5*s+0.3*s*s))
    (Vector3 (0.3+0.2*s) (0.6-0.4*s) (-0.5+0.6*s))
    (Vector3 0.2 (-0.4) 0.6)

tip :: Double -> K.Jet (Vector3 (Quantity Length Double))
tip s = fmap (fmap millimetres) $ K.Jet
    (Vector3 (100+20*s+3*s*s) (50-5*s) (30+2*s*s))
    (Vector3 (20+6*s) (-5) (4*s))
    (Vector3 6 0 4)

configuration :: Double -> K.Jet K.Configuration
configuration s = case (tip s,angles s) of
    (K.Jet p dp ddp,K.Jet a da dda) -> K.Jet (K.Configuration p a) (K.Configuration dp da) (K.Configuration ddp dda)

-- Value-only functions. Their derivatives come from ad, independently of the
-- explicit first/second derivatives above. Both interpretations run the same
-- path in the tests and benchmark.
path :: Floating a => Double -> a -> Vector3 (Quantity Length a)
path tool s = A.toolTip (millimetres (realToFrac tool)) (slideValues s) (angleValues s)

-- Matrix composition and direct vector action must describe the same head.
framePath :: Floating a => Double -> a -> Vector3 (Quantity Length a)
framePath tool s = F.coordinates (F.applyPoint (A.pose (slideValues s) (angleValues s))
    (F.point (millimetres <$> Vector3 0 0 (-realToFrac tool))))

slideValues :: Num a => a -> Vector3 (Quantity Length a)
slideValues s = millimetres <$> Vector3 (100+20*s+3*s*s) (50-5*s) (30+2*s*s)

angleValues :: Fractional a => a -> Vector3 (K.Angle a)
angleValues s = K.radians <$> Vector3 (0.2+0.3*s+0.1*s*s) (-0.4+0.6*s-0.2*s*s) (0.7-0.5*s+0.3*s*s)

fixedTipSlides :: Floating a => a -> Vector3 (Quantity Length a)
fixedTipSlides s = A.compensate (millimetres 100)
    (millimetres <$> Vector3 200 150 50) (K.radians <$> Vector3 0 (pi*s/2) 0)
