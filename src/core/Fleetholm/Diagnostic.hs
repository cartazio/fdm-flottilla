-- Provisional library API; awaiting Carter's design review.
-- Author: Carter Schonwald
module Fleetholm.Diagnostic
    ( Source (..), Span (..), Located (..), Severity (..), Diagnostic (..)
    , Report (..), reportWarnings, reportDiagnostics
    , Validate, runValidation, fromReport, failure, warning
    ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Text (Text)

data Source = Source { sourceName :: !FilePath, sourceLine :: !Int }
    deriving (Eq, Show)

-- Columns are one-based Unicode character positions, with exclusive end.
data Span = Span { source :: !Source, startColumn :: !Int, endColumn :: !Int }
    deriving (Eq, Show)

data Located a = Located { location :: !Span, locatedValue :: a }
    deriving (Eq, Show, Functor)

data Severity = Warning | Error deriving (Eq, Show)
data Diagnostic = Diagnostic
    { severity :: !Severity, diagnosticSpan :: !Span, diagnosticCode :: !Text
    , diagnosticMessage :: !Text
    } deriving (Eq, Show)

data Report a = Report ![Diagnostic] !(Either (NonEmpty Diagnostic) a)
    deriving (Eq, Show, Functor)

reportWarnings :: Report a -> [Diagnostic]
reportWarnings (Report warnings _) = warnings

reportDiagnostics :: Report a -> [Diagnostic]
reportDiagnostics (Report warnings result) = warnings ++ either toList (const []) result

newtype Validate a = Validate (Seq Diagnostic, Either (NonEmpty Diagnostic) a)

instance Functor Validate where
    fmap f (Validate (w, result)) = Validate (w, fmap f result)

instance Applicative Validate where
    pure a = Validate (Seq.empty, Right a)
    Validate (w, f) <*> Validate (v, x) = Validate (w <> v, combine f x)
      where
        combine (Left a) (Left b) = Left (a <> b)
        combine (Left a) _ = Left a
        combine _ (Left b) = Left b
        combine (Right g) (Right y) = Right (g y)

runValidation :: Validate a -> Report a
runValidation (Validate (warnings, result)) = Report (toList warnings) result

-- Re-enter independent validation after a dependent stage has produced a
-- report. This preserves both warning order and every accumulated error.
fromReport :: Report a -> Validate a
fromReport (Report warnings result) = Validate (Seq.fromList warnings, result)

failure :: Span -> Text -> Text -> Validate a
failure span' code message = Validate
    (Seq.empty, Left (Diagnostic Error span' code message :| []))

warning :: Span -> Text -> Text -> Validate ()
warning span' code message = Validate
    (Seq.singleton (Diagnostic Warning span' code message), Right ())
