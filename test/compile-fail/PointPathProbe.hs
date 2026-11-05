{-# LANGUAGE CPP #-}
-- Author: Carter Schonwald
module PointPathProbe where

import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Reference.PointPath qualified as P
import Fleetholm.Reference.PosePath qualified as R
import Fleetholm.Reference.TimeLaw qualified as T
import Fleetholm.Mechanics
#if defined(SAMPLE_FRAME) || defined(MOTION_FRAME) || defined(POSE_FRAME)
import Data.Coerce (coerce)
#endif

data Work
data Tool
data World

#ifdef SAMPLE_FRAME
probe :: P.Sample Work -> P.Sample Tool
probe = coerce
#elif defined(MOTION_FRAME)
probe :: P.Motion Work -> P.Motion Tool
probe = coerce
#elif defined(DERIVATIVE_POINT)
probe :: P.Sample Work -> F.Point Work Double
probe = P.firstDerivative
#elif defined(VELOCITY_ACCELERATION)
probe :: P.Motion Work -> F.Vector Work Acceleration Double
probe = P.velocity
#elif defined(SPEED_PROGRESS)
probe :: P.Sample Work -> P.Motion Work
probe = P.retime (millimetresPerSecond 1) (T.perSecondSquared 0)
#elif defined(POSE_FRAME)
probe :: R.Sample Tool Work -> R.Sample Tool World
probe = coerce
#elif defined(ANGLE_LENGTH)
probe :: R.Sample Tool Work -> F.Vector Work Length Double
probe = R.angularFirst
#elif defined(ANGULAR_LINEAR)
probe :: R.Motion Tool Work -> F.Vector Work Speed Double
probe = R.angularVelocity
#elif defined(ATTACHED_FRAME)
probe :: R.Sample Tool Work -> F.Point Work Double -> P.Sample Work
probe = R.attachedPoint
#else
probe :: P.Sample Work -> P.Motion Work
probe = P.retime (T.perSecond 1) (T.perSecondSquared 0)
poseControl :: R.Sample Tool Work -> F.Point Tool Double -> P.Sample Work
poseControl = R.attachedPoint
#endif
