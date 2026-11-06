{-# LANGUAGE CPP #-}
-- Author: Carter Schonwald
module StepCoordinateProbe where

import Data.Coerce (coerce)
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Motion.JointPath qualified as J
import Data.List.NonEmpty (NonEmpty (..))

data Motor
#ifdef MIXED_START
probe :: S.Grid PlaneAngle Motor -> Either S.Problem (S.Cursor PlaneAngle Motor)
probe grid = S.start grid (S.stepIndex 0) (C.printTime (seconds 0)) (millimetres 0)
#elif defined(MIXED_PHASE)
probe :: S.Precision -> S.PolynomialPhase Length -> S.Cursor PlaneAngle Motor
    -> Either S.Problem ([S.Crossing PlaneAngle Motor],S.Cursor PlaneAngle Motor)
probe = S.advancePolynomial
#elif defined(COERCE_GRID)
probe :: S.Grid Length Motor -> S.Grid PlaneAngle Motor
probe = coerce
#elif defined(COERCE_CROSSING)
probe :: S.Crossing Length Motor -> S.Crossing PlaneAngle Motor
probe = coerce
#elif defined(BAD_RATE_UNITS)
probe p = J.admit J.Rotary
    (J.Limits (radians 0) (radians 1) (millimetresPerSecond 1) (radiansPerSecondSquared 1))
    (J.Boundaries (radiansPerSecond 0) (radiansPerSecond 0)) (p :| [])
#elif defined(COERCE_ADMITTED)
probe :: J.Admitted Length Speed Acceleration -> J.Admitted PlaneAngle AngularSpeed AngularAcceleration
probe = coerce
#else
probe :: S.Grid PlaneAngle Motor -> Either S.Problem (S.Cursor PlaneAngle Motor)
probe grid = S.start grid (S.stepIndex 0) (C.printTime (seconds 0)) (radians 0)
#endif
