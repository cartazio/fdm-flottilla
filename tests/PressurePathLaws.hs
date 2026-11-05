{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module PressurePathLaws (run) where

import Candidate.Mechanics
import Candidate.Path qualified as P
import Candidate.PressureAdvance qualified as A
import Candidate.PressurePath qualified as B
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Diagnostic (Located (..), Source (..), Span (..))
import Fleetholm.IR qualified as IR
import ShapedPathLaws qualified as Fixture

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    window <- right (A.window (seconds (1/25)))
    forM_ [P.IntegrateCoefficients,P.EndpointKnots] $ \lowering -> do
      track <- Fixture.compileMode lowering "G1 X1 E.02 F600\nG1 X2\nG1 E.04\nG1 Z1 E.06\nG1 X3 E.04\nG4 P10\nM400"
      forM_ (P.events track) $ \(Located loc event) -> case event of
        P.Travel _ eligibility -> check "admitted eligibility survives each phase expansion"
            (eligibility == if sourceLine (source loc) == 1 then A.Eligible else A.Ineligible)
        _ -> pure ()
      prepared <- right (B.prepare (seconds (1/20)) track)
      forM_ [A.Disabled,A.Smoothed window] $ \mode -> do
        let symbolic = B.compile A.Symbolic mode prepared
            interpolated = B.compile A.Interpolated mode prepared
        check "pressure compiler methods agree after G-code lowering"
            (B.compiled symbolic == B.compiled interpolated)
        check "barriers retain their nominal source times"
            (B.barriers symbolic == [Located loc time | Located loc (P.Barrier time) <- P.events track])
        forM_ (A.polynomials (B.compiled symbolic)) $ \polynomial -> do
            attributed <- right (B.attribute symbolic polynomial)
            check "every polynomial region has an attribution" (length attributed == length (A.regions polynomial))
            forM_ [0,1/7,2/5,6/7,1] $ \fraction -> do
                let time = add (A.polynomialStart polynomial) (scale fraction (A.polynomialDuration polynomial))
                check "compiler pressure output agrees with prepared integral"
                    (A.compiledSample (B.compiled symbolic) time == A.sample mode (B.reference prepared) time)
        let IR.XYZE _ _ _ e = P.finalPosition track
        check "pressure tail returns to the integrated nominal extrusion endpoint"
            (A.compiledSample (B.compiled symbolic) (A.compiledEnd (B.compiled symbolic)) == e)
    empty <- Fixture.compile "M400\nM400"
    prepared <- right (B.prepare (seconds (1/20)) empty)
    let output = B.compile A.Symbolic (A.Smoothed window) prepared
    check "empty motion needs no fabricated positive-duration piece"
        (null (A.polynomials (B.compiled output)) && length (B.barriers output) == 2)
    check "negative advance is rejected" (case B.prepare (seconds (-1)) empty of Left _ -> True; _ -> False)
    foreignPiece <- right (A.piece (seconds 1) (millimetresPerSecond 0) (millimetresPerSecondSquared 0) (seconds 0) A.Ineligible)
    let foreignOutput = A.compile A.Symbolic A.Disabled (A.restExtended (millimetres 1) (foreignPiece :| []))
    forM_ (A.polynomials foreignOutput) $ \polynomial ->
        check "attribution refuses a polynomial outside its output" (B.attribute output polynomial == Left B.ForeignPolynomial)
    putStrLn "pressure path: admitted eligibility, both exact lowerings, projected extrusion, polynomial compilation, attribution and nominal barriers passed"
