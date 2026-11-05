-- Author: Carter Schonwald
module PressurePolynomialLaws (run) where

import Fleetholm.Mechanics
import Fleetholm.Motion.Pressure.Advance qualified as P
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    window <- right (P.window (seconds (1/25)))
    a <- right (P.piece (seconds (1/10)) (millimetresPerSecond 0) (millimetresPerSecondSquared 20) (seconds (1/20)) P.Eligible)
    b <- right (P.piece (seconds (1/10)) (millimetresPerSecond 2) (millimetresPerSecondSquared (-10)) (seconds (1/10)) P.Ineligible)
    c <- right (P.piece (seconds (1/10)) (millimetresPerSecond (-1)) (millimetresPerSecondSquared 0) (seconds (1/30)) P.Eligible)
    let quartics = P.polynomials (P.compile P.Symbolic (P.Smoothed window) (P.restExtended (millimetres 0) (a :| [])))
    check "smoothing can genuinely produce quartic position pieces" (any ((== 5) . length . P.coefficients) quartics)
    steady <- right (P.piece (seconds 1) (millimetresPerSecond 0) (millimetresPerSecondSquared 2) (seconds (1/20)) P.Eligible)
    let steadyOutput = P.compile P.Symbolic (P.Smoothed window) (P.restExtended (millimetres 0) (steady :| []))
        interior = [p | p <- P.polynomials steadyOutput, P.polynomialStart p <= seconds (1/2),
            add (P.polynomialStart p) (P.polynomialDuration p) > seconds (1/2)]
    case interior of
        [p] -> do
            let local = difference (seconds (1/2)) (P.polynomialStart p)
            check "normalized derivative converts to physical speed with the duration scale"
                (P.polynomialVelocity p local == Just (millimetresPerSecond (11/10)))
            check "second derivative has coherent physical acceleration units"
                (P.polynomialAcceleration p local == Just (millimetresPerSecondSquared 2))
        _ -> fail "interior polynomial missing"
    forM_ [P.stationary (millimetres 7),P.restExtended (millimetres 0) (a :| []),
            P.restExtended (millimetres 3) (a :| [b,c])] $ \track ->
      forM_ [P.Disabled,P.Smoothed window] $ \mode -> do
        let symbolic = P.compile P.Symbolic mode track
            interpolated = P.compile P.Interpolated mode track
        check "symbolic and interpolation compilers agree exactly" (P.polynomials symbolic == P.polynomials interpolated)
        forM_ (P.polynomials symbolic) $ \polynomial -> do
            check "pressure output has degree at most four" (length (P.coefficients polynomial) <= 5)
            check "positive duration and explicit local sampling domain"
                (P.polynomialDuration polynomial > seconds 0
                && P.evaluatePolynomial polynomial (seconds (-1)) == Nothing
                && P.polynomialVelocity polynomial (add (P.polynomialDuration polynomial) (seconds 1)) == Nothing)
            forM_ [0,1/7,2/5,3/5,6/7,1] $ \u -> do
                let local = scale u (P.polynomialDuration polynomial)
                    time = add (P.polynomialStart polynomial) local
                check "compiled polynomial agrees with exact integral away from interpolation nodes"
                    (P.evaluatePolynomial polynomial local == Just (P.sample mode track time))
        forM_ [-1/10,0,1/20,1/10,1/5,3/10,1/2] $ \time ->
            check "compiled rest extension agrees with evaluator" (P.compiledSample symbolic (seconds time) == P.sample mode track (seconds time))
        forM_ (zip (P.polynomials symbolic) (drop 1 (P.polynomials symbolic))) $ \(left,next) -> do
            check "compiled pressure positions join continuously"
                (P.evaluatePolynomial left (P.polynomialDuration left) == P.evaluatePolynomial next (seconds 0))
            case mode of
                P.Disabled -> pure ()
                P.Smoothed _ -> check "triangular smoothing joins first derivatives exactly"
                    (P.polynomialVelocity left (P.polynomialDuration left) == P.polynomialVelocity next (seconds 0))
    putStrLn "pressure polynomials: symbolic/interpolated equality, quartic degree, exact evaluator agreement, support and first-derivative joins passed"
