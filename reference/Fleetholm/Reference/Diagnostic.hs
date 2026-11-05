-- Experimental diagnostics. Source spans and diagnostic taxonomy remain open.
-- Author: Carter Schonwald
module Fleetholm.Reference.Diagnostic
    ( Diagnostic (..), Warning (..), Validate, runValidate, failure, warning
    ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

data Diagnostic = Diagnostic !String !String deriving (Eq, Show)
data Warning = Warning !String !String deriving (Eq, Show)

newtype Validate a = Validate (Seq Warning, Either (NonEmpty Diagnostic) a)

instance Functor Validate where
    fmap f (Validate (warnings, result)) = Validate (warnings, fmap f result)

instance Applicative Validate where
    pure x = Validate (Seq.empty, Right x)
    Validate (ws, f) <*> Validate (vs, x) = Validate (ws <> vs, combine f x)
      where
        combine (Left a) (Left b) = Left (a <> b)
        combine (Left a) _ = Left a
        combine _ (Left b) = Left b
        combine (Right g) (Right y) = Right (g y)

-- Deliberately no Monad: independent failures accumulate under (<*>).
runValidate :: Validate a -> ([Warning], Either (NonEmpty Diagnostic) a)
runValidate (Validate (warnings, result)) = (toList warnings, result)

failure :: Diagnostic -> Validate a
failure diagnostic = Validate (Seq.empty, Left (diagnostic :| []))

warning :: Warning -> Validate ()
warning diagnostic = Validate (Seq.singleton diagnostic, Right ())
