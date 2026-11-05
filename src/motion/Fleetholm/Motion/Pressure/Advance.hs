-- Exact piecewise-polynomial pressure-advance reference.
-- Author: Carter Schonwald
module Fleetholm.Motion.Pressure.Advance
    ( Participation (..), Piece, piece, Problem (..), Window, window, halfWidth
    , Mode (..), Track, restExtended, stationary, nominal, sample, trackDuration
    , Method (..), Region (..), Compiled, compile, compiledBegin, compiledEnd, compiledSample, polynomials
    , Polynomial, polynomialStart, polynomialDuration, coefficients, regions
    , evaluatePolynomial, polynomialVelocity, polynomialAcceleration
    ) where

import Fleetholm.Mechanics
import Data.List.NonEmpty (NonEmpty (..))
import Data.Foldable (toList)
import Data.Set qualified as Set
import Data.Traversable (mapAccumL)

type LengthQ = Quantity Length Rational
type TimeQ = Quantity Time Rational
data Participation = Eligible | Ineligible deriving (Eq, Show)
newtype Advance = Advance TimeQ deriving (Eq, Show)
data Piece = Piece !TimeQ !(Quantity Speed Rational) !(Quantity Acceleration Rational) !Advance !Participation
    deriving (Eq, Show)
data Problem = NonPositiveDuration | NegativeAdvance | NonPositiveWindow deriving (Eq, Show)

piece :: TimeQ -> Quantity Speed Rational -> Quantity Acceleration Rational -> TimeQ -> Participation
    -> Either (NonEmpty Problem) Piece
piece dt speed acceleration advance eligibility = case faults of
    [] -> Right (Piece dt speed acceleration (Advance advance) eligibility)
    p:ps -> Left (p :| ps)
  where
    faults = [NonPositiveDuration | dt <= seconds 0] ++ [NegativeAdvance | advance < seconds 0]

newtype Window = Window TimeQ deriving (Eq, Show)

halfWidth :: Window -> TimeQ
halfWidth (Window h) = h

-- The caller supplies the full smoothing width. Its half is required on both
-- sides of an observation; this is a noncausal trajectory transform.
window :: TimeQ -> Either Problem Window
window width | width > seconds 0 = Right (Window (scale (1/2) width))
             | otherwise = Left NonPositiveWindow

data Mode = Disabled | Smoothed !Window deriving (Eq, Show)
data Stamped = Stamped !TimeQ !LengthQ !Piece deriving (Eq, Show)
data Track = Track !LengthQ !LengthQ !TimeQ [Stamped] deriving (Eq, Show)

stationary :: LengthQ -> Track
stationary position = Track position position (seconds 0) []

-- Nominal positions are accumulated exactly, so adjacent pieces agree on
-- position. Velocity may change at a boundary. Constant exterior extension is
-- explicit in this constructor; live queue support is a separate obligation.
restExtended :: LengthQ -> NonEmpty Piece -> Track
restExtended initial pieces = Track initial final total (toList stamped)
  where
    step (time,position) p@(Piece dt speed acceleration _ _) =
        ((add time dt,add position (acceleratedDistance speed acceleration dt)),Stamped time position p)
    ((total,final),stamped) = mapAccumL step (seconds 0,initial) pieces

trackDuration :: Track -> TimeQ
trackDuration (Track _ _ total _) = total

nominal :: Track -> TimeQ -> LengthQ
nominal (Track initial final total pieces) time
    | time < seconds 0 = initial
    | time >= total = final
    | otherwise = foldr at final pieces
  where
    at (Stamped start position (Piece dt speed acceleration _ _)) rest
        | time >= start && time < add start dt = add position (acceleratedDistance speed acceleration (difference time start))
        | otherwise = rest

sample :: Mode -> Track -> TimeQ -> LengthQ
sample Disabled track time = nominal track time
sample (Smoothed (Window h)) (Track initial final total pieces) time =
    foldl' add (add before after) (contribution <$> pieces)
  where
    left = difference time h
    right = add time h
    zero = millimetres 0
    before = weighted initial zero zero left (min right (seconds 0))
    after = weighted final zero zero (max left total) right
    contribution (Stamped start position (Piece dt speed acceleration (Advance coefficient) eligibility)) =
        let local = difference time start
            advance = case eligibility of Eligible -> coefficient; Ineligible -> seconds 0
            velocity = advanceSpeed speed acceleration local
            c0 = add (add position (acceleratedDistance speed acceleration local)) (travelDistance velocity advance)
            c1 = travelDistance (advanceSpeed velocity acceleration advance) h
            c2 = acceleratedDistance (millimetresPerSecond 0) acceleration h
        in weighted c0 c1 c2 (max left start) (min right (add start dt))
    -- u=(x-time)/h. After normalization the triangular weight is 1-|u|,
    -- so each polynomial coefficient and the integrated result have length
    -- units. There is no untyped integral carrying hidden powers of seconds.
    weighted c0 c1 c2 lo hi
        | lo >= hi = zero
        | otherwise = add (integrate 1 lo (min hi time)) (integrate (-1) (max lo time) hi)
      where
        integrate sign a b
            | a >= b = zero
            | otherwise =
                let u = ratio (difference a time) h
                    v = ratio (difference b time) h
                    moment :: Int -> Rational
                    moment n = (v^n-u^n)/fromIntegral n
                    i0 = moment 1 + sign*moment 2
                    i1 = moment 2 + sign*moment 3
                    i2 = moment 3 + sign*moment 4
                in add (add (scale i0 c0) (scale i1 c1)) (scale i2 c2)

-- Position coefficients use u=(t-start)/duration, so every coefficient has
-- length units. No hidden seconds powers live in untyped position coefficients.
data Method = Symbolic | Interpolated deriving (Eq, Show)
data Region = InitialRest | SourcePiece !Int | FinalRest deriving (Eq, Show)
data Polynomial = Polynomial !TimeQ !TimeQ !(NonEmpty LengthQ) [Region] deriving (Eq, Show)
data Compiled = Compiled !LengthQ !LengthQ !TimeQ !TimeQ [Polynomial] deriving (Eq, Show)

polynomialStart, polynomialDuration :: Polynomial -> TimeQ
polynomialStart (Polynomial t _ _ _) = t
polynomialDuration (Polynomial _ dt _ _) = dt
coefficients :: Polynomial -> NonEmpty LengthQ
coefficients (Polynomial _ _ cs _) = cs
regions :: Polynomial -> [Region]
regions (Polynomial _ _ _ rs) = rs
compiledBegin, compiledEnd :: Compiled -> TimeQ
compiledBegin (Compiled _ _ t _ _) = t
compiledEnd (Compiled _ _ _ t _) = t
polynomials :: Compiled -> [Polynomial]
polynomials (Compiled _ _ _ _ ps) = ps

evalLength :: Foldable f => f LengthQ -> Rational -> LengthQ
evalLength cs u = foldr (\c rest -> add c (scale u rest)) (millimetres 0) cs
derivative :: Foldable f => f LengthQ -> [LengthQ]
derivative cs = zipWith scale [1..] (drop 1 (toList cs))
inPolynomial :: Polynomial -> TimeQ -> Bool
inPolynomial p t = t >= seconds 0 && t <= polynomialDuration p
evaluatePolynomial :: Polynomial -> TimeQ -> Maybe LengthQ
evaluatePolynomial p t
    | inPolynomial p t = Just (evalLength (coefficients p) (ratio t (polynomialDuration p)))
    | otherwise = Nothing
polynomialVelocity :: Polynomial -> TimeQ -> Maybe (Quantity Speed Rational)
polynomialVelocity p t
    | inPolynomial p t = Just (millimetresPerSecond
        (inMillimetres (evalLength (derivative (coefficients p)) (ratio t dt)) / inSeconds dt))
    | otherwise = Nothing
  where dt = polynomialDuration p
polynomialAcceleration :: Polynomial -> TimeQ -> Maybe (Quantity Acceleration Rational)
polynomialAcceleration p t
    | inPolynomial p t = Just (millimetresPerSecondSquared
        (inMillimetres (evalLength (derivative (derivative (coefficients p))) (ratio t dt)) / (inSeconds dt * inSeconds dt)))
    | otherwise = Nothing
  where dt = polynomialDuration p

compiledSample :: Compiled -> TimeQ -> LengthQ
compiledSample (Compiled initial final begin end ps) t
    | t < begin = initial
    | t >= end = final
    | otherwise = foldr at final ps
  where
    at p rest
        | t >= polynomialStart p && t < add (polynomialStart p) (polynomialDuration p) =
            evalLength (coefficients p) (ratio (difference t (polynomialStart p)) (polynomialDuration p))
        | otherwise = rest

-- Internal polynomial operations distinguish dimensionless scalar polynomials
-- from length-valued polynomials. Only scalar-by-length products are needed.
combine :: (a -> a -> a) -> [a] -> [a] -> [a]
combine _ [] ys = ys
combine _ xs [] = xs
combine f (x:xs) (y:ys) = f x y : combine f xs ys
plusScalar :: [Rational] -> [Rational] -> [Rational]
plusScalar = combine (+)
timesScalar :: [Rational] -> [Rational] -> [Rational]
timesScalar [] _ = []
timesScalar (x:xs) ys = plusScalar ((x*) <$> ys) (0 : timesScalar xs ys)
timesLength :: [Rational] -> [LengthQ] -> [LengthQ]
timesLength [] _ = []
timesLength (x:xs) ys = combine add (scale x <$> ys) (millimetres 0 : timesLength xs ys)
minusLength :: [LengthQ] -> [LengthQ] -> [LengthQ]
minusLength xs ys = combine add xs (scale (-1) <$> ys)
evalScalar :: [Rational] -> Rational -> Rational
evalScalar cs u = foldr (\c rest -> c+u*rest) 0 cs
power :: Int -> [Rational] -> [Rational]
power n p = foldl' timesScalar [1] (replicate n p)
linearCombination :: [(LengthQ,[Rational])] -> [LengthQ]
linearCombination = foldl' (combine add) [] . map (\(q,cs) -> (`scale` q) <$> cs)
canonical :: [LengthQ] -> NonEmpty LengthQ
canonical cs = case reverse (dropWhile (== millimetres 0) (reverse cs)) of [] -> millimetres 0 :| []; y:ys -> y :| ys

-- Five exact values determine a degree-at-most-four polynomial. Both methods
-- share the analytically established partition and provenance; their coefficient
-- construction is separate. Interpolation is a reference, not a numerical fit.
interpolate :: (Rational -> LengthQ) -> [LengthQ]
interpolate f = linearCombination [(f x,basis x) | x <- nodes]
  where
    nodes = [0,1/4,1/2,3/4,1]
    basis x = foldl' timesScalar [1] [[-y/(x-y),1/(x-y)] | y <- nodes, y /= x]

compile :: Method -> Mode -> Track -> Compiled
compile _ _ (Track initial final total []) = Compiled initial final (seconds 0) total []
compile _ Disabled (Track initial final total input) = Compiled initial final (seconds 0) total
    [Polynomial start dt (canonical [position,travelDistance speed dt,
        acceleratedDistance (millimetresPerSecond 0) acceleration dt]) [SourcePiece i] |
        (i,Stamped start position (Piece dt speed acceleration _ _)) <- zip [0..] input]
compile method mode@(Smoothed (Window h)) track@(Track initial final total input) =
    Compiled initial final begin end (map build (zip knots (drop 1 knots)))
  where
    begin = scale (-1) h
    end = add total h
    sourceKnots = seconds 0 : total : [start | Stamped start _ _ <- input]
    knots = Set.toAscList (Set.fromList (begin:end:
        [t | boundary <- sourceKnots, offset <- [scale (-1) h,seconds 0,h],
             let t = add boundary offset, t >= begin, t <= end]))
    rest at position = Stamped at position (Piece (scale 2 h) (millimetresPerSecond 0)
        (millimetresPerSecondSquared 0) (Advance (seconds 0)) Ineligible)
    extended = (InitialRest,rest (scale (-2) h) initial)
        : zipWith (\i p -> (SourcePiece i,p)) [0..] input ++ [(FinalRest,rest total final)]
    build (start,endTime) =
        let dt = difference endTime start
            active = [(region,part) | (region,p) <- extended, let part = contribution start dt p, not (null part)]
            cs = case method of
                Symbolic -> foldl' (combine add) [] (snd <$> active)
                Interpolated -> interpolate (\u -> sample mode track (add start (scale u dt)))
        in Polynomial start dt (canonical cs) (fst <$> active)
    contribution start dt (Stamped sourceStart position (Piece sourceDuration v a (Advance k) eligibility)) =
        let effective = case eligibility of Eligible -> k; Ineligible -> seconds 0
            b0 = add position (travelDistance v effective)
            b1 = travelDistance (advanceSpeed v a effective) h
            b2 = acceleratedDistance (millimetresPerSecond 0) a h
            center = [ratio (difference start sourceStart) h,ratio dt h]
            shifted n = plusScalar [n] center
            choose cmp x y = if cmp (evalScalar x (1/2)) (evalScalar y (1/2)) then x else y
            lower x = choose (>=) x [0]
            upper x = choose (<=) x [ratio sourceDuration h]
            primitive z = linearCombination [(b0,z),(scale (1/2) b1,power 2 z),(scale (1/3) b2,power 3 z)]
            weightedPrimitive z = linearCombination [(scale (1/2) b0,power 2 z),
                (scale (1/3) b1,power 3 z),(scale (1/4) b2,power 4 z)]
            integrate sign lo hi
                | evalScalar lo (1/2) >= evalScalar hi (1/2) = []
                | otherwise = combine add
                    (timesLength (plusScalar [1] ((negate sign*) <$> center))
                        (minusLength (primitive hi) (primitive lo)))
                    (scale sign <$> minusLength (weightedPrimitive hi) (weightedPrimitive lo))
        in combine add (integrate 1 (lower (shifted (-1))) (upper center))
            (integrate (-1) (lower center) (upper (shifted 1)))
