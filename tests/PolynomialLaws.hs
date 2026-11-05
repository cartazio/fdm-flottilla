-- Author: Carter Schonwald
module PolynomialLaws (run) where

import Candidate.Polynomial qualified as P
import Control.Monad (forM_, unless)
import Data.List (group, sort)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

multiply :: [Rational] -> [Rational] -> [Rational]
multiply [] _ = []
multiply (x:xs) ys = plus (map (x*) ys) (0:multiply xs ys)
  where
    plus [] bs = bs
    plus as [] = as
    plus (a:as) (b:bs) = a+b:plus as bs

factored :: [Rational] -> P.Polynomial
factored = P.polynomial . foldl multiply [1] . map (\r -> [-r,1])

finite :: P.Polynomial -> IO [P.Root]
finite p = case P.roots p of P.Everywhere -> fail "expected finite roots"; P.Finite rs -> pure rs

narrow :: P.Root -> P.Root
narrow = until (\r -> P.upper r-P.lower r <= 1/100000000) P.refine

run :: IO ()
run = do
    check "zero polynomial has a distinct root-set denotation" (case P.roots (P.polynomial [0,0]) of P.Everywhere -> True; _ -> False)
    constant <- finite (P.polynomial [3])
    check "nonzero constant has no roots" (null constant)
    let cases = [[a,b,c,d] | a <- [-1,0,1/3,1], b <- [0,1/3,2/3,2], c <- [1/3,1/2,2/3], d <- [1/3,2/3,1]]
    forM_ cases $ \factors -> do
        let p = factored factors
            expected = group (sort (filter (\r -> r >= 0 && r <= 1) factors))
        rs <- map narrow <$> finite p
        check "distinct rational roots recovered including endpoint and repeated roots" (length rs == length expected)
        forM_ (zip rs expected) $ \(r,grouped) -> case grouped of
            [] -> fail "empty factor group"
            x:_ -> do
                let multiplicity = length grouped
                    after = signum (product [x-y | y <- factors, y /= x])
                check "exact rational root enclosed" (P.lower r <= x && x <= P.upper r)
                check "one-sided signs retain multiplicity parity" (P.signAfter r == after && P.signBefore r == (if even multiplicity then after else negate after))
        check "root order is semantic" (and (zipWith (\a b -> P.compareRoots a b == LT) rs (drop 1 rs)))
        let (lo,hi) = P.unitBounds p
        forM_ [0,1/7,1/3,2/3,6/7,1] $ \u -> check "Bernstein bounds contain exact evaluation" (P.evaluate p u >= lo && P.evaluate p u <= hi)
        let sites = sort (0:1:filter (\x -> x > 0 && x < 1) factors)
            expectedNegative = any ((< 0) . P.evaluate p) (sites ++ zipWith (\a b -> (a+b)/2) sites (drop 1 sites))
        check "negative witness agrees with independent known-factor sign partition"
            (case P.negativeWitness p of Nothing -> not expectedNegative; Just u -> expectedNegative && P.evaluate p u < 0)
    irrational <- map narrow <$> finite (P.polynomial [-1/2,0,0,0,1])
    check "quartic irrational root isolated without rounded radicals" (case irrational of
        [r] -> P.lower r^ (4::Int) <= 1/2 && P.upper r^ (4::Int) >= 1/2 && P.signBefore r == -1 && P.signAfter r == 1
        _ -> False)
    repeated <- finite (P.polynomial [1/4,0,-1,0,1])
    simple <- finite (P.polynomial [-1/2,0,1])
    check "shared irrational roots compare equal across defining polynomials" (case (repeated,simple) of
        ([a],[b]) -> P.compareRoots a b == EQ && P.signBefore a == 1 && P.signAfter a == 1
        _ -> False)
    close <- map narrow <$> finite (factored [1/3,1/3+1/10000])
    check "close roots remain distinct" (case close of [a,b] -> P.compareRoots a b == LT && P.upper a < P.lower b; _ -> False)
    four <- map narrow <$> finite (P.polynomial [7/400,-3/10,13/10,-2,1])
    check "all four irrational quartic roots isolated" (length four == 4
        && map P.signBefore four == [1,-1,1,-1] && map P.signAfter four == [-1,1,-1,1]
        && and (zipWith (\a b -> P.upper a < P.lower b) four (drop 1 four)))
    let nonnegative = [P.polynomial [],P.polynomial [1],P.polynomial [0,1,-1],
            P.polynomial [1/4,-1,1],P.polynomial [1/4,0,-1,0,1]]
    forM_ nonnegative $ \p -> check "nonnegativity accepts zero and tangent equality" (P.negativeWitness p == Nothing)
    forM_ [P.polynomial [-1],P.polynomial [0,-1,1],P.polynomial [7/400,-3/10,13/10,-2,1],
            P.polynomial [1/4-1/100000000,-1,1]] $ \p -> case P.negativeWitness p of
        Nothing -> fail "negative interval was missed"
        Just u -> check "negative witness is an exact point in the domain" (u >= 0 && u <= 1 && P.evaluate p u < 0)
    putStrLn ("polynomial: " ++ show (length cases) ++ " factored quartics, endpoint/repeated roots, side signs, Bernstein bounds and irrational-root comparisons passed")
    putStrLn "polynomial: exact nonnegativity agrees with known-factor sign partitions; equality, zero, narrow negative regions and endpoint-root gaps passed"
