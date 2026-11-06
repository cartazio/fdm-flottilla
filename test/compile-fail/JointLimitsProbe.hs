{-# LANGUAGE CPP #-}
-- Author: Carter Schonwald
module JointLimitsProbe where

import Fleetholm.Mechanics
import Fleetholm.Reference.Differentiation (Jet (..))
import Fleetholm.Reference.JointLimits qualified as J

probe :: J.Joint ()
#ifdef LINEAR_ANGULAR_LIMITS
probe = J.Linear () (J.Limits (radiansPerSecond 1) (radiansPerSecondSquared 1))
    (millimetres <$> Jet 0 1 0)
#elif defined(ROTARY_LINEAR_DERIVATIVES)
probe = J.Rotary () (J.Limits (radiansPerSecond 1) (radiansPerSecondSquared 1))
    (millimetres <$> Jet 0 1 0)
#else
probe = J.Rotary () (J.Limits (radiansPerSecond 1) (radiansPerSecondSquared 1))
    (radians <$> Jet 0 1 0)
#endif
