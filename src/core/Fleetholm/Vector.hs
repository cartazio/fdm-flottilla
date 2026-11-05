-- Small fixed shape shared by geometry and machine models.
-- Author: Carter Schonwald
module Fleetholm.Vector (Vector3 (..)) where

data Vector3 a = Vector3 !a !a !a
    deriving (Eq, Show, Functor, Foldable, Traversable)
