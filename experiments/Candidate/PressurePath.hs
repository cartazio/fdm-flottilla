-- Nominal extrusion and admitted pressure eligibility from the host compiler.
-- Author: Carter Schonwald
module Candidate.PressurePath
    ( Prepared, prepare, reference, Problem (..), Output, compile, compiled, barriers
    , Attribution (..), AttributionProblem (..), attribute
    ) where

import Candidate.Mechanics
import Candidate.Path qualified as P
import Candidate.PressureAdvance qualified as A
import Data.Bifunctor (first)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as Map
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes)
import Fleetholm.Diagnostic (Located (..), Span)
import Fleetholm.IR qualified as IR

type TimeQ = Quantity Time Rational
data Problem = NegativeAdvance | PieceProblem !Span !A.Problem deriving (Eq, Show)
data Prepared = Prepared !A.Track !(IntMap Span) [Located TimeQ] deriving (Eq, Show)
data Output = Output !Prepared !A.Compiled deriving (Eq, Show)
data Attribution = InitialRest | FromSource !Span | FinalRest deriving (Eq, Show)
data AttributionProblem = ForeignPolynomial | MissingSource !Int deriving (Eq, Show)

reference :: Prepared -> A.Track
reference (Prepared track _ _) = track
compiled :: Output -> A.Compiled
compiled (Output _ result) = result
-- These remain nominal annotations. Joint Cartesian/extruder draining and
-- execution completion are not supplied by this finite pressure branch.
barriers :: Output -> [Located TimeQ]
barriers (Output (Prepared _ _ markers) _) = markers

-- Constant coefficient adapter. Disabled versus smoothing-active is selected
-- separately at compile time: zero coefficient need not imply disabled filtering
-- in this core denotation. Native zero-advance chrome can explicitly choose Disabled.
prepare :: TimeQ -> P.Track -> Either (NonEmpty Problem) Prepared
prepare advance track
    | advance < seconds 0 = Left (NegativeAdvance :| [])
    | otherwise = do
        inputs <- catMaybes <$> traverse convert (P.events track)
        let IR.XYZE _ _ _ initial = P.initialPosition track
            pressure = maybe (A.stationary initial) (A.restExtended initial) (NE.nonEmpty (snd <$> inputs))
            sources = Map.fromList (zip [0..] (fst <$> inputs))
            markers = [Located loc time | Located loc (P.Barrier time) <- P.events track]
        pure (Prepared pressure sources markers)
  where
    e (IR.XYZE _ _ _ value) = value
    convert (Located loc event) = case event of
        P.Barrier _ -> Right Nothing
        P.Hold dt | dt == seconds 0 -> Right Nothing
                  | otherwise -> make loc dt (millimetresPerSecond 0) (millimetresPerSecondSquared 0) A.Ineligible
        P.Travel phase participation -> make loc (P.phaseDuration phase)
            (e (P.phaseVelocity phase)) (e (P.phaseAcceleration phase)) participation
    make loc dt v a participation = do
        value <- first (fmap (PieceProblem loc)) (A.piece dt v a advance participation)
        pure (Just (loc,value))

compile :: A.Method -> A.Mode -> Prepared -> Output
compile method mode prepared = Output prepared (A.compile method mode (reference prepared))

attribute :: Output -> A.Polynomial -> Either AttributionProblem [Attribution]
attribute (Output (Prepared _ sources _) result) polynomial
    | polynomial `notElem` A.polynomials result = Left ForeignPolynomial
    | otherwise = traverse locate (A.regions polynomial)
  where
    locate A.InitialRest = Right InitialRest
    locate A.FinalRest = Right FinalRest
    locate (A.SourcePiece i) = maybe (Left (MissingSource i)) (Right . FromSource) (Map.lookup i sources)
