-- Executable comparison, not a selected general machine API.
-- Author: Carter Schonwald
module Fleetholm.Reference.HeadKinematics
    ( Angle, radians, inRadians, Configuration (..), Jet (..), Method (..)
    , toolTip, compensate, ProgressRate, perSecond, ProgressAcceleration, perSecondSquared
    , AngularSpeed, inRadiansPerSecond, AngularAcceleration, inRadiansPerSecondSquared
    , Motion (..), retime
    ) where

import Fleetholm.Mechanics
import Fleetholm.Vector (Vector3 (..))

type LengthQ = Quantity Length Double
newtype Angle = Angle Double deriving (Eq, Show)
radians :: Double -> Angle
radians = Angle
inRadians :: Angle -> Double
inRadians (Angle a) = a

-- The scalar parameter s is dimensionless. These are actual derivatives,
-- not Taylor coefficients divided by factorials, and not time derivatives.
data Jet a = Jet { value :: !a, first :: !a, second :: !a } deriving (Eq, Show, Functor)
data Configuration = Configuration
    { slides :: !(Vector3 LengthQ), rotary :: !(Vector3 Angle) } deriving (Eq, Show)
data Method = ClosedForm | JointComposition deriving (Eq, Show)

zipV :: (a -> b -> c) -> Vector3 a -> Vector3 b -> Vector3 c
zipV f (Vector3 a b c) (Vector3 x y z) = Vector3 (f a x) (f b y) (f c z)
zipJ :: (a -> b -> c) -> Jet a -> Jet b -> Jet c
zipJ f (Jet a da dda) (Jet b db ddb) = Jet (f a b) (f da db) (f dda ddb)
distribute :: Jet (Vector3 a) -> Vector3 (Jet a)
distribute (Jet (Vector3 x y z) (Vector3 dx dy dz) (Vector3 ddx ddy ddz)) =
    Vector3 (Jet x dx ddx) (Jet y dy ddy) (Jet z dz ddz)
gather :: Vector3 (Jet a) -> Jet (Vector3 a)
gather (Vector3 (Jet x dx ddx) (Jet y dy ddy) (Jet z dz ddz)) =
    Jet (Vector3 x y z) (Vector3 dx dy dz) (Vector3 ddx ddy ddz)

multiply :: Jet Double -> Jet Double -> Jet Double
multiply (Jet a da dda) (Jet b db ddb) = Jet (a*b) (da*b+a*db) (dda*b+2*da*db+a*ddb)
sine, cosine :: Jet Angle -> Jet Double
sine angles = let Jet a da dda = inRadians <$> angles in
    Jet (sin a) (cos a*da) (cos a*dda-sin a*da*da)
cosine angles = let Jet a da dda = inRadians <$> angles in
    Jet (cos a) (-sin a*da) (-sin a*dda-cos a*da*da)

-- Multiplication by a dimensionless rotation coefficient preserves length.
scaleJet :: Jet Double -> Jet LengthQ -> Jet LengthQ
scaleJet (Jet a da dda) (Jet b db ddb) = Jet (scale a b)
    (add (scale da b) (scale a db))
    (add (add (scale dda b) (scale (2*da) db)) (scale a ddb))

-- Concrete mechanism: XYZ slides locate a common ABC pivot. The rotary chain
-- maps tool coordinates by Rz(C) Ry(B) Rx(A); tool tip is (0,0,-length).
-- Coincident pivots are an explicit machine assumption, not a universal model.
offset :: Method -> LengthQ -> Jet (Vector3 Angle) -> Jet (Vector3 LengthQ)
offset method lengthQ angles = gather $ case method of
    ClosedForm ->
        let x = zipJ (+) (multiply cc (multiply sb ca)) (multiply sc sa)
            y = zipJ (-) (multiply sc (multiply sb ca)) (multiply cc sa)
            z = multiply cb ca
        in fmap (fmap (\coefficient -> scale (-coefficient) lengthQ)) (Vector3 x y z)
    JointComposition -> rotateZ c (rotateY b (rotateX a tool))
  where
    Vector3 a b c = distribute angles
    sa = sine a; ca = cosine a; sb = sine b; cb = cosine b; sc = sine c; cc = cosine c
    zero = Jet (millimetres 0) (millimetres 0) (millimetres 0)
    tool = Vector3 zero zero (Jet (scale (-1) lengthQ) (millimetres 0) (millimetres 0))
    rotateX angle (Vector3 x y z) = Vector3 x
        (zipJ difference (scaleJet (cosine angle) y) (scaleJet (sine angle) z))
        (zipJ add (scaleJet (sine angle) y) (scaleJet (cosine angle) z))
    rotateY angle (Vector3 x y z) = Vector3
        (zipJ add (scaleJet (cosine angle) x) (scaleJet (sine angle) z)) y
        (zipJ difference (scaleJet (cosine angle) z) (scaleJet (sine angle) x))
    rotateZ angle (Vector3 x y z) = Vector3
        (zipJ difference (scaleJet (cosine angle) x) (scaleJet (sine angle) y))
        (zipJ add (scaleJet (sine angle) x) (scaleJet (cosine angle) y)) z

toolTip :: Method -> LengthQ -> Jet Configuration -> Jet (Vector3 LengthQ)
toolTip method tool configuration = zipJ (zipV add) (slides <$> configuration)
    (offset method tool (rotary <$> configuration))

-- This is the inverse for the specified angles of this particular head, not
-- an orientation solver or a general inverse-kinematics branch selection rule.
compensate :: Method -> LengthQ -> Jet (Vector3 LengthQ) -> Jet (Vector3 Angle) -> Jet Configuration
compensate method tool tip angles = zipJ Configuration
    (zipJ (zipV difference) tip (offset method tool angles)) angles

newtype ProgressRate = ProgressRate Double deriving (Eq, Show)
newtype ProgressAcceleration = ProgressAcceleration Double deriving (Eq, Show)
newtype AngularSpeed = AngularSpeed Double deriving (Eq, Show)
newtype AngularAcceleration = AngularAcceleration Double deriving (Eq, Show)
perSecond :: Double -> ProgressRate
perSecond = ProgressRate
perSecondSquared :: Double -> ProgressAcceleration
perSecondSquared = ProgressAcceleration
inRadiansPerSecond :: AngularSpeed -> Double
inRadiansPerSecond (AngularSpeed x) = x
inRadiansPerSecondSquared :: AngularAcceleration -> Double
inRadiansPerSecondSquared (AngularAcceleration x) = x

data Motion = Motion
    { configuration :: !Configuration
    , linearVelocity :: !(Vector3 (Quantity Speed Double))
    , rotaryVelocity :: !(Vector3 AngularSpeed)
    , linearAcceleration :: !(Vector3 (Quantity Acceleration Double))
    , rotaryAcceleration :: !(Vector3 AngularAcceleration) } deriving (Eq, Show)

-- Chain rule for q(s(t)). Keeping the curvature term is essential even when
-- the time law has constant speed: q''(s) sdot^2 + q'(s) sddot.
retime :: ProgressRate -> ProgressAcceleration -> Jet Configuration -> Motion
retime (ProgressRate speed) (ProgressAcceleration acceleration) (Jet q dq ddq) = Motion q
    (millimetresPerSecond . (*speed) . inMillimetres <$> slides dq)
    (AngularSpeed . (*speed) . inRadians <$> rotary dq)
    (zipV (\u v -> millimetresPerSecondSquared (chain (inMillimetres u) (inMillimetres v))) (slides dq) (slides ddq))
    (zipV (\u v -> AngularAcceleration (chain (inRadians u) (inRadians v))) (rotary dq) (rotary ddq))
  where chain u v = u*acceleration + v*speed*speed
