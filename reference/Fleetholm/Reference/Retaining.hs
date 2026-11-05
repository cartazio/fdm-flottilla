{-# LANGUAGE GeneralizedNewtypeDeriving #-}
-- Candidate B: failure returns the tentative modal state; warnings survive.
-- Author: Carter Schonwald
module Fleetholm.Reference.Retaining (Elaborate, run, elaborate, reject) where

import Fleetholm.Reference.Command
import Fleetholm.Reference.Diagnostic
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT, runExceptT, throwE)
import Control.Monad.Trans.State.Strict (StateT, get, put, runStateT)
import Control.Monad.Trans.Writer.Strict (Writer, runWriter, tell)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq

newtype Elaborate a = Elaborate
    (ExceptT (NonEmpty Diagnostic) (StateT Modal (Writer (Seq Warning))) a)
    deriving newtype (Functor, Applicative, Monad)

run :: Modal -> Elaborate a -> ([Warning], (Either (NonEmpty Diagnostic) a, Modal))
run initial (Elaborate action) =
    let (result, warnings) = runWriter (runStateT (runExceptT action) initial)
    in (toList warnings, result)

elaborate :: Policy -> MoveSyntax -> Elaborate Motion
elaborate policy syntax = Elaborate $ do
    old <- lift get
    let (warnings, result) = runValidate (validate policy old syntax)
    lift (lift (tell (Seq.fromList warnings)))
    case result of
        Left errors -> throwE errors
        Right (motion, new) -> lift (put new) >> pure motion

reject :: Diagnostic -> Elaborate a
reject diagnostic = Elaborate (throwE (diagnostic :| []))
