{-# LANGUAGE RankNTypes #-}
-- Numerical interpretations of a smooth coordinate function. Author: Carter Schonwald
module Fleetholm.Reference.Differentiation (Jet (..), Method (..), differentiate) where

import Numeric.AD.Mode.Tower qualified as Tower
import Numeric.AD.Mode.Forward qualified as Forward

-- Actual derivatives, not factorial-scaled Taylor coefficients. This is a
-- numerical coordinate container; it does not identify points with tangents.
data Jet a = Jet { value :: !a, first :: !a, second :: !a } deriving (Eq, Show, Functor)
data Method = Tower | NestedForward deriving (Eq, Show)

differentiate :: Functor f => Method -> (forall a. Floating a => a -> f a)
              -> Double -> Jet (f Double)
differentiate Tower path s = gather (firstThree <$> Tower.diffsF path s)
  where
    -- The library may terminate a stream whose remaining derivatives vanish.
    firstThree (x:dx:ddx:_) = Jet x dx ddx
    firstThree [x,dx] = Jet x dx 0
    firstThree [x] = Jet x 0 0
    firstThree [] = Jet 0 0 0
    gather values = Jet (value <$> values) (first <$> values) (second <$> values)
differentiate NestedForward path s = Jet (fst <$> firsts) (snd <$> firsts) secondDerivatives
  where
    -- Fixed order, with repeated work: value/first together, second separately.
    firsts = Forward.diffF' path s
    secondDerivatives = Forward.diffF (\x -> Forward.diffF path x) s
