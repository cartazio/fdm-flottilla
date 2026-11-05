{-# LANGUAGE CPP #-}
-- Author: Carter Schonwald
module PointPathProbe where

import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Reference.PointPath qualified as P
import Fleetholm.Reference.TimeLaw qualified as T
import Fleetholm.Mechanics
#if defined(SAMPLE_FRAME) || defined(MOTION_FRAME)
import Data.Coerce (coerce)
#endif

data Work
data Tool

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
#else
probe :: P.Sample Work -> P.Motion Work
probe = P.retime (T.perSecond 1) (T.perSecondSquared 0)
#endif
