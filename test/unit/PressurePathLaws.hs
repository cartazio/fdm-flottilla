{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module PressurePathLaws (run) where

import Fleetholm.Mechanics
import Fleetholm.Clock qualified as C
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.Pressure.Advance qualified as A
import Fleetholm.Motion.Pressure.Path qualified as B
import Fleetholm.Motion.Pulse qualified as Pulse
import Fleetholm.Motion.Steps qualified as S
import Control.Monad (forM, forM_, unless)
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Diagnostic (Located (..), Source (..), Span (..))
import Fleetholm.IR qualified as IR
import ShapedPathLaws qualified as Fixture

data Extruder
data Device

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    window <- right (A.window (seconds (1/25)))
    pitch <- right (S.pitch (millimetres (1/400)))
    precision <- right (S.precision (seconds (1/1000000000000)))
    coarsePrecision <- right (S.precision (seconds (1/1000000000)))
    rate <- right (C.rate 12000000 :: Either C.Problem (C.Rate Device))
    let grid = S.grid pitch (millimetres 0) :: S.Grid Length Extruder
        origin = C.printTime (seconds 7)
        clock = C.clock origin (C.tickPosition (1/7)) rate
        signature = map (\e -> (S.direction e,S.destination e))
    ambiguityCounts <- forM [P.IntegrateCoefficients,P.EndpointKnots] $ \lowering -> do
      track <- Fixture.compileMode lowering "G1 X1 E.02 F600\nG1 X2\nG1 E.04\nG1 Z1 E.06\nG1 X3 E.04\nG4 P10\nM400"
      forM_ (P.events track) $ \(Located loc event) -> case event of
        P.Travel _ eligibility -> check "admitted eligibility survives each phase expansion"
            (eligibility == if sourceLine (source loc) == 1 then A.Eligible else A.Ineligible)
        _ -> pure ()
      prepared <- right (B.prepare (seconds (1/20)) track)
      forM [A.Disabled,A.Smoothed window] $ \mode -> do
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
        (attributed,final) <- right (B.steps precision grid (S.stepIndex 0) origin symbolic)
        (coarse,_) <- right (B.steps coarsePrecision grid (S.stepIndex 0) origin symbolic)
        let events = B.crossing <$> attributed
            result = B.compiled symbolic
            sourceTime instant = add (A.compiledBegin result) (C.elapsed instant origin)
            distance event instant = difference (A.sample mode (B.reference prepared) (sourceTime instant)) (S.boundary event)
        check "pressure crossing cursor includes full leading and trailing support"
            (S.time final == C.after (difference (A.compiledEnd result) (A.compiledBegin result)) origin && S.position final == e)
        check "every crossing retains contributing source regions" (all (not . null . B.contributions) attributed)
        forM_ events $ \event -> do
            let lo = inMillimetres (distance event (S.earliest event))
                hi = inMillimetres (distance event (S.latest event))
            check "pressure crossing enclosure certifies the exact integral boundary" (case S.direction event of
                S.Forward -> lo <= 0 && hi >= 0
                S.Backward -> lo >= 0 && hi <= 0)
            check "pressure crossing respects requested physical time precision"
                (C.elapsed (S.latest event) (S.earliest event) <= seconds (1/1000000000000))
        check "refinement preserves crossing sequence and narrows each time enclosure"
            (signature events == signature (B.crossing <$> coarse)
            && and [S.earliest (B.crossing old) <= S.earliest new && S.latest new <= S.latest (B.crossing old)
                | (old,new) <- zip coarse events])
        requests <- traverse (right . Pulse.quantize Pulse.NearestTiesUp clock) events
        check "pressure crossings feed certified existing pulse quantization" (length requests == length events && not (null requests))
        check "physical step cell contains the final pressure coordinate"
            (abs (inMillimetres (difference e (S.commandedPosition final))) <= 1/800)
        case mode of
            A.Disabled -> do
                (nominal,nominalFinal) <- right (P.steps M.Cartesian P.Extruder precision grid (S.stepIndex 0) origin track)
                check "disabled pressure agrees with the existing quadratic extrusion lowering"
                    (signature events == signature [event | Located _ (P.Cross event) <- nominal] && final == nominalFinal)
            A.Smoothed _ -> pure ()
        pure (length (filter isLeft (map (Pulse.quantize Pulse.NearestTiesUp clock . B.crossing) coarse)))
    check "coarse pressure enclosures exercise retained tick ambiguity, resolved by explicit refinement" (sum (concat ambiguityCounts) > 0)
    empty <- Fixture.compile "M400\nM400"
    prepared <- right (B.prepare (seconds (1/20)) empty)
    let output = B.compile A.Symbolic (A.Smoothed window) prepared
    check "empty motion needs no fabricated positive-duration piece"
        (null (A.polynomials (B.compiled output)) && length (B.barriers output) == 2)
    (emptySteps,emptyCursor) <- right (B.steps precision grid (S.stepIndex 0) origin output)
    check "empty pressure compilation preserves step cursor time and index"
        (null emptySteps && S.time emptyCursor == origin && S.index emptyCursor == S.stepIndex 0)
    check "negative advance is rejected" (case B.prepare (seconds (-1)) empty of Left _ -> True; _ -> False)
    foreignPiece <- right (A.piece (seconds 1) (millimetresPerSecond 0) (millimetresPerSecondSquared 0) (seconds 0) A.Ineligible)
    let foreignOutput = A.compile A.Symbolic A.Disabled (A.restExtended (millimetres 1) (foreignPiece :| []))
    forM_ (A.polynomials foreignOutput) $ \polynomial ->
        check "attribution refuses a polynomial outside its output" (B.attribute output polynomial == Left B.ForeignPolynomial)
    putStrLn "pressure path: admitted eligibility, both exact lowerings, projected extrusion, polynomial compilation, attribution and nominal barriers passed"
    putStrLn ("pressure path: exact quartic crossings, source-integral brackets, full support, 12 MHz quantization and explicit refinement of "
        ++ show (sum (concat ambiguityCounts)) ++ " ambiguous coarse enclosures passed")
