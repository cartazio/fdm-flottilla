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
probe :: Point Tool -> Point Work
probe = coerce
#elif defined(FRAME_COMPOSE)
probe :: Transform Tool Machine -> Transform Work Machine -> Transform Tool Work
probe tool work = compose work tool
#elif defined(FRAME_VECTOR)
probe :: Transform Tool Work -> Vector Tool Speed -> Point Work
probe transform velocity = applyPoint transform velocity
#else
probe :: Transform Tool Machine -> Transform Work Machine -> Transform Tool Work
probe = relative
#endif
