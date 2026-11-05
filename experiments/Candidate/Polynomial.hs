-- Exact scalar polynomial reference on the closed unit interval.
-- Author: Carter Schonwald
module Candidate.Polynomial
    ( Polynomial, polynomial, coefficients, evaluate, derivative, unitBounds, negativeWitness
    , Roots (..), Root, roots, lower, upper, refine, compareRoots, signBefore, signAfter
    ) where

import Data.List (find)

-- Increasing powers, with no trailing zero coefficients. This is scalar algebra;
-- physical clients must explicitly choose their normalization and units.
newtype Polynomial = Polynomial [Rational] deriving (Eq, Show)

polynomial :: [Rational] -> Polynomial
polynomial = Polynomial . reverse . dropWhile (== 0) . reverse
coefficients :: Polynomial -> [Rational]
coefficients (Polynomial cs) = cs
evaluate :: Polynomial -> Rational -> Rational
evaluate (Polynomial cs) x = foldr (\c rest -> c+x*rest) 0 cs
derivative :: Polynomial -> Polynomial
derivative (Polynomial cs) = polynomial (zipWith (*) [1..] (drop 1 cs))

minus :: Polynomial -> Polynomial -> Polynomial
minus (Polynomial xs) (Polynomial ys) = polynomial (go xs ys)
  where
    go [] bs = negate <$> bs
    go as [] = as
    go (a:as) (b:bs) = a-b:go as bs
scaled :: Rational -> Polynomial -> Polynomial
scaled s (Polynomial cs) = polynomial ((s*) <$> cs)
zero :: Polynomial -> Bool
zero (Polynomial cs) = null cs
degree :: Polynomial -> Int
degree (Polynomial cs) = length cs-1

-- Internal callers always supply a nonzero divisor. Euclidean division is exact
-- over Q; each subtraction strictly reduces the dividend's degree.
divide :: Polynomial -> Polynomial -> (Polynomial,Polynomial)
divide p q = go p (polynomial [])
  where
    go r quotient
        | degree r < degree q = (quotient,r)
        | otherwise =
            let k = degree r-degree q
                c = last (coefficients r)/last (coefficients q)
                term = polynomial (replicate k 0 ++ [c])
                multiple = polynomial (replicate k 0 ++ coefficients (scaled c q))
            in go (minus r multiple) (minus quotient (scaled (-1) term))
monic :: Polynomial -> Polynomial
monic p | zero p = p
        | otherwise = scaled (recip (last (coefficients p))) p
common :: Polynomial -> Polynomial -> Polynomial
common a b | zero b = monic a
           | otherwise = common b (snd (divide a b))

sturm :: Polynomial -> [Polynomial]
sturm p = p : go p (derivative p)
  where
    go a b | zero b = []
           | otherwise = b : go b (scaled (-1) (snd (divide a b)))
variations :: [Polynomial] -> Rational -> Int
variations chain x = length (filter id (zipWith (/=) signs (drop 1 signs)))
  where signs = filter (/= 0) [signum (evaluate p x) | p <- chain]

-- At a square-free root the zero-deleting variation equals its right limit.
-- Thus V(a)-V(b) counts (a,b]; removing b gives the open-interval count.
countOpen :: Polynomial -> [Polynomial] -> Rational -> Rational -> Int
countOpen p chain a b
    | a >= b = 0
    | otherwise = variations chain a-variations chain b-if evaluate p b == 0 then 1 else 0
countClosed :: Polynomial -> Rational -> Rational -> Int
countClosed p a b
    | a > b || degree p < 1 = 0
    | a == b = if evaluate p a == 0 then 1 else 0
    | otherwise = countOpen p (sturm p) a b
        + (if evaluate p a == 0 then 1 else 0) + (if evaluate p b == 0 then 1 else 0)

data Equation = Equation !Polynomial !Polynomial [Polynomial] deriving Show
-- A point is an exact rational root. A proper interval has nonroot endpoints
-- and contains exactly one distinct root of the original polynomial.
data Root = Root !Equation !Rational !Rational deriving Show
data Roots = Everywhere | Finite [Root] deriving Show

lower, upper :: Root -> Rational
lower (Root _ a _) = a
upper (Root _ _ b) = b

roots :: Polynomial -> Roots
roots original
    | zero original = Everywhere
    | degree original == 0 = Finite []
    | otherwise = Finite (endpoint 0 ++ isolate 0 1 ++ endpoint 1)
  where
    squareFree = fst (divide original (common original (derivative original)))
    chain = sturm squareFree
    equation = Equation original squareFree chain
    endpoint x = [Root equation x x | evaluate squareFree x == 0]
    isolate a b
        | count == 0 = []
        | count == 1 && evaluate squareFree a /= 0 && evaluate squareFree b /= 0 = [Root equation a b]
        | otherwise = isolate a mid ++ endpoint mid ++ isolate mid b
      where
        count = countOpen squareFree chain a b
        mid = (a+b)/2

-- Refinement preserves the root, not merely a sign change. Even-multiplicity
-- roots are isolated by the square-free equation too.
refine :: Root -> Root
refine r@(Root equation@(Equation _ squareFree chain) a b)
    | a == b = r
    | evaluate squareFree mid == 0 = Root equation mid mid
    | countOpen squareFree chain a mid == 1 = Root equation a mid
    | otherwise = Root equation mid b
  where mid = (a+b)/2

-- Equality across defining polynomials is decided by a common root in the
-- intersection. Distinct algebraic roots eventually have disjoint enclosures.
compareRoots :: Root -> Root -> Ordering
compareRoots left@(Root (Equation _ p _) a b) right@(Root (Equation _ q _) c d)
    | b < c = LT
    | d < a = GT
    | countClosed (common p q) (max a c) (min b d) > 0 = EQ
    | otherwise = separate left right
  where
    separate x y
        | upper x < lower y = LT
        | upper y < lower x = GT
        | otherwise = separate (refine x) (refine y)

signBefore, signAfter :: Root -> Rational
signBefore (Root (Equation p _ _) a b)
    | a < b = signum (evaluate p a)
    | otherwise = atRoot (-1) p a
signAfter (Root (Equation p _ _) a b)
    | a < b = signum (evaluate p b)
    | otherwise = atRoot 1 p a
atRoot :: Rational -> Polynomial -> Rational -> Rational
atRoot side p x = go 0 p
  where
    go n q | evaluate q x /= 0 = side^n * signum (evaluate q x)
           | otherwise = go (n+1 :: Int) (derivative q)

-- Power-to-Bernstein conversion: b_k=sum_{i<=k} a_i C(k,i)/C(n,i).
-- Bernstein basis functions are nonnegative and sum to one on [0,1],
-- so their coefficient hull bounds the image without approximating extrema.
unitBounds :: Polynomial -> (Rational,Rational)
unitBounds (Polynomial []) = (0,0)
unitBounds (Polynomial cs) = (minimum bs,maximum bs)
  where
    n = length cs-1
    choose a b = product [toInteger (a-b+1)..toInteger a] `div` product [1..toInteger b]
    bs = [sum [c * fromInteger (choose k i)/fromInteger (choose n i) | (i,c) <- zip [0..k] cs] | k <- [0..n]]

-- Nothing means nonnegative everywhere on [0,1], including equality. A witness
-- is an exact point with negative value, not necessarily an extremum or the
-- earliest failure. A root interval's two endpoints sample both local signs;
-- rational midpoints cover the gaps, including gaps between exact point roots.
negativeWitness :: Polynomial -> Maybe Rational
negativeWitness p
    | fst (unitBounds p) >= 0 = Nothing
    | otherwise = case roots p of
        Everywhere -> Nothing
        Finite rs -> find ((< 0) . evaluate p)
            ([0,1] ++ concatMap (\r -> [lower r,upper r]) rs
                ++ [(a+b)/2 | (a,b) <- zip (0:map upper rs) (map lower rs ++ [1]), a < b])
