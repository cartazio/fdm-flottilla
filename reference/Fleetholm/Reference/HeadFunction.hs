{-# LANGUAGE RankNTypes #-}
-- Value-only mechanism and an AD interpretation. Author: Carter Schonwald
-- Same coincident-pivot head as HeadKinematics; not a general machine API.
module Fleetholm.Reference.HeadFunction (pose, toolTip, compensate, differentiate, differentiateForward) where

import Fleetholm.Mechanics
import Fleetholm.Reference.Frame (Angle, inRadians)
import Fleetholm.Reference.Frame qualified as Frame
import Fleetholm.Reference.Differentiation (Jet)
import Fleetholm.Reference.Differentiation qualified as D
import Fleetholm.Vector (Vector3 (..))

zipV :: (a -> b -> c) -> Vector3 a -> Vector3 b -> Vector3 c
zipV f (Vector3 a b c) (Vector3 x y z) = Vector3 (f a x) (f b y) (f c z)

-- Same head as the direct vector action below, now expressed as a full pose.
-- The caller names the tool/pivot frame and the frame containing the slides.
pose :: Floating a => Vector3 (Quantity Length a) -> Vector3 (Angle a) -> Frame.Transform tool machine a
pose slides (Vector3 a b c) = Frame.compose (Frame.translation (Frame.vector slides))
    (Frame.compose (Frame.rotation Frame.Z c)
        (Frame.compose (Frame.rotation Frame.Y b) (Frame.rotation Frame.X a)))

-- The three rotations act on lengths. Their coefficients are dimensionless;
-- scalar polymorphism lets Double and AD interpret the very same expression.
offset :: Floating a => Quantity Length a -> Vector3 (Angle a) -> Vector3 (Quantity Length a)
offset tool (Vector3 a b c) = rotateZ c (rotateY b (rotateX a tip))
  where
    tip = Vector3 (millimetres 0) (millimetres 0) (scale (-1) tool)
    rotateX angle (Vector3 x y z) =
        let s = sin (inRadians angle); co = cos (inRadians angle)
        in Vector3 x (difference (scale co y) (scale s z)) (add (scale s y) (scale co z))
    rotateY angle (Vector3 x y z) =
        let s = sin (inRadians angle); co = cos (inRadians angle)
        in Vector3 (add (scale co x) (scale s z)) y (difference (scale co z) (scale s x))
    rotateZ angle (Vector3 x y z) =
        let s = sin (inRadians angle); co = cos (inRadians angle)
        in Vector3 (difference (scale co x) (scale s y)) (add (scale s x) (scale co y)) z

toolTip :: Floating a => Quantity Length a -> Vector3 (Quantity Length a)
        -> Vector3 (Angle a) -> Vector3 (Quantity Length a)
toolTip tool slides angles = zipV add slides (offset tool angles)

-- Solve only for slides with the rotary coordinates already specified.
compensate :: Floating a => Quantity Length a -> Vector3 (Quantity Length a)
           -> Vector3 (Angle a) -> Vector3 (Quantity Length a)
compensate tool tip angles = zipV difference tip (offset tool angles)

-- The independent variable is DIMENSIONLESS progress, so these derivatives
-- still have units of length. This is deliberately not a time derivative API.
-- Unit unwrapping is confined to the AD boundary; geometry retains quantities.
differentiate :: (forall a. Floating a => a -> Vector3 (Quantity Length a))
              -> Double -> Jet (Vector3 (Quantity Length Double))
differentiate path s = fmap (fmap millimetres) (D.differentiate D.Tower (fmap inMillimetres . path) s)

-- Fixed derivative order, using branded nested forward differentiation.
-- This evaluates value/first derivative together, then the second derivative
-- separately. It trades that repeated work for a fixed-size scalar algebra.
differentiateForward :: (forall a. Floating a => a -> Vector3 (Quantity Length a))
                     -> Double -> Jet (Vector3 (Quantity Length Double))
differentiateForward path s = fmap (fmap millimetres) (D.differentiate D.NestedForward (fmap inMillimetres . path) s)
