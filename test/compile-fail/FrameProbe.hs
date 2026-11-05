{-# LANGUAGE CPP #-}
module FrameProbe where

import Fleetholm.Reference.Frame
#ifdef FRAME_COERCE
import Data.Coerce (coerce)
#endif
import Fleetholm.Mechanics (Speed)

data Tool
data Work
data Machine

#ifdef FRAME_COERCE
probe :: Point Tool Double -> Point Work Double
probe = coerce
#elif defined(FRAME_COMPOSE)
probe :: Transform Tool Machine Double -> Transform Work Machine Double -> Transform Tool Work Double
probe tool work = compose work tool
#elif defined(FRAME_VECTOR)
probe :: Transform Tool Work Double -> Vector Tool Speed Double -> Point Work Double
probe transform velocity = applyPoint transform velocity
#else
probe :: Transform Tool Machine Double -> Transform Work Machine Double -> Transform Tool Work Double
probe = relative
#endif
