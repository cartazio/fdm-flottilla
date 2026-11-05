{-# LANGUAGE RankNTypes, RoleAnnotations #-}
-- Rigid-pose path candidate, angular vectors in the destination frame.
-- Author: Carter Schonwald
module Fleetholm.Reference.PosePath
    ( Sample (..), Motion (..), sample, retime, attachedPoint ) where

import Fleetholm.Mechanics
import Fleetholm.Reference.Differentiation qualified as D
import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Reference.PointPath qualified as P
import Fleetholm.Reference.TimeLaw qualified as T
import Fleetholm.Vector (Vector3 (..))

type role Sample nominal nominal
data Sample from to = Sample
    { poseValue :: !(F.Transform from to Double)
    , originFirst :: !(F.Vector to Length Double)
    , originSecond :: !(F.Vector to Length Double)
    , angularFirst :: !(F.Vector to PlaneAngle Double)
    , angularSecond :: !(F.Vector to PlaneAngle Double)
    } deriving (Eq, Show)

-- Linear components are derivatives of the moving origin. They are not the
-- translational component of an se(3) spatial twist, which differs by omega x t.
type role Motion nominal nominal
data Motion from to = Motion
    { pose :: !(F.Transform from to Double)
    , originVelocity :: !(F.Vector to Speed Double)
    , originAcceleration :: !(F.Vector to Acceleration Double)
    , angularVelocity :: !(F.Vector to AngularSpeed Double)
    , angularAcceleration :: !(F.Vector to AngularAcceleration Double)
    } deriving (Eq, Show)

type Matrix = Vector3 (Vector3 Double)
data Coordinates a = Coordinates (Vector3 (Vector3 a)) (Vector3 a) deriving Functor

sample :: D.Method -> (forall a. Floating a => a -> F.Transform from to a) -> Double -> Sample from to
sample method path s = case D.differentiate method coordinates s of
    D.Jet (Coordinates r _) (Coordinates dr dt) (Coordinates ddr ddt) ->
        Sample (path s) (F.vector (millimetres <$> dt)) (F.vector (millimetres <$> ddt))
            (F.vector (radians <$> vee (multiply dr (transpose r))))
            (F.vector (radians <$> vee (multiply ddr (transpose r))))
  where
    coordinates :: Floating a => a -> Coordinates a
    coordinates x = let transform = path x in
        Coordinates (F.rotationRows transform) (inMillimetres <$> F.components (F.translationVector transform))

-- omega-hat = R' R^T. Its derivative is R'' R^T + R' R'^T;
-- the latter term is symmetric, so it vanishes under skew projection.
-- vee projects skew parts to suppress the symmetric floating-point residue.
vee :: Matrix -> Vector3 Double
vee (Vector3 (Vector3 _ a b) (Vector3 c _ d) (Vector3 e f _)) =
    Vector3 ((f-d)/2) ((b-e)/2) ((c-a)/2)

transpose :: Matrix -> Matrix
transpose (Vector3 (Vector3 a b c) (Vector3 d e f) (Vector3 g h i)) =
    Vector3 (Vector3 a d g) (Vector3 b e h) (Vector3 c f i)
multiply :: Matrix -> Matrix -> Matrix
multiply a b = (\row -> dot row <$> transpose b) <$> a
  where dot (Vector3 x y z) (Vector3 u v w) = x*u+y*v+z*w
zipV :: (a -> b -> c) -> Vector3 a -> Vector3 b -> Vector3 c
zipV f (Vector3 a b c) (Vector3 x y z) = Vector3 (f a x) (f b y) (f c z)

retime :: T.ProgressRate -> T.ProgressAcceleration -> Sample from to -> Motion from to
retime rate accelerationRate (Sample transform dt ddt w dw) = Motion transform
    (F.vector (T.lengthRate rate <$> F.components dt))
    (F.vector (zipV (T.lengthAcceleration rate accelerationRate) (F.components dt) (F.components ddt)))
    (F.vector (T.angleRate rate <$> F.components w))
    (F.vector (zipV (T.angleAcceleration rate accelerationRate) (F.components w) (F.components dw)))

-- A point rigidly attached to the source frame. No local sliding term:
-- p' = t' + omega x r; p'' = t'' + omega' x r + omega x (omega x r).
attachedPoint :: Sample from to -> F.Point from Double -> P.Sample to
attachedPoint (Sample transform dt ddt w dw) p = P.Sample (F.applyPoint transform p)
    (F.vector (zipV add (F.components dt) tangential))
    (F.vector (zipV add (F.components ddt) (zipV add (cross alpha r) (cross omega tangential))))
  where
    r = F.components (F.applyVector transform (F.vector (F.coordinates p)))
    omega = inRadians <$> F.components w
    alpha = inRadians <$> F.components dw
    tangential = cross omega r
    cross (Vector3 a b c) (Vector3 x y z) = Vector3
        (difference (scale b z) (scale c y))
        (difference (scale c x) (scale a z))
        (difference (scale a y) (scale b x))
