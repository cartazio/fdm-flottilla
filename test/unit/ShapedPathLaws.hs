{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module ShapedPathLaws (run, compile, compileMode) where

import Fleetholm.Clock qualified as K
import Fleetholm.Motion.Compile qualified as C
import Fleetholm.Motion.Extrusion qualified as E
import Fleetholm.Motion.InputShaper qualified as I
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Path qualified as P
import Fleetholm.Motion.ShapedPath qualified as H
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Vector (Vector3 (..))
import CompileLaws qualified as Fixture
import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Text qualified as Text
import Fleetholm.Diagnostic (Located (..))
import Fleetholm.IR qualified as IR

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

compile :: Text -> IO P.Track
compile = compileMode P.EndpointKnots

compileMode :: P.Mode -> Text -> IO P.Track
compileMode mode text = do
    config <- Fixture.settings E.Ready
    program <- Fixture.program text
    (_,trace) <- Fixture.success (C.run config IR.origin (C.emitProgram program))
    case P.lower mode trace of P.Report _ result -> right result

sourceAt :: P.Track -> H.Placement -> Quantity Time Rational -> H.Source
sourceAt track placement time
    | time < H.sourceFrom placement = H.RestBefore (H.sourceFrom placement)
    | time >= H.sourceUntil placement = H.RestAfter (H.sourceUntil placement)
    | otherwise = go time (P.events track)
  where
    go _ [] = error "source attribution outside the published path"
    go t (Located loc event:rest) = case event of
        P.Barrier _ -> go t rest
        P.Hold dt | t < dt -> H.SourceInterval loc
                  | otherwise -> go (difference t dt) rest
        P.Travel phase _ | t < P.phaseDuration phase -> H.SourceInterval loc
                       | otherwise -> go (difference t (P.phaseDuration phase)) rest

-- Independent rest extension of the source event stream.
nominal :: P.Track -> Quantity Time Rational -> IR.XYZE (Quantity Length Rational)
nominal track time
    | time <= seconds 0 = P.initialPosition track
    | time >= P.duration track = P.finalPosition track
    | otherwise = go (P.initialPosition track) time (P.events track)
  where
    go p _ [] = p
    go p t (Located _ event:rest) = case event of
        P.Barrier _ -> go p t rest
        P.Hold dt | t < dt -> p
                  | otherwise -> go p (difference t dt) rest
        P.Travel phase _ | t < P.phaseDuration phase -> maybe (error "oracle source interval invalid") id (P.sample phase t)
                       | otherwise -> go (P.endsAtPosition phase) (difference t (P.phaseDuration phase)) rest

expected :: Vector3 I.Kernel -> P.Track -> Quantity Time Rational -> IR.XYZE (Quantity Length Rational)
expected kernels track time = IR.XYZE x y z e
  where
    xyz t = let IR.XYZE a b c _ = nominal track t in Vector3 a b c
    Vector3 x y z = I.shapeVector kernels xyz time
    IR.XYZE _ _ _ e = nominal track time

data Motor
run :: IO ()
run = do
    a <- right (I.kernel ((seconds 0,1) :| [(seconds (1/50),1)]))
    b <- right (I.kernel ((seconds 0,2) :| [(seconds (1/100),1)]))
    signed <- right (I.kernel ((seconds 0,2) :| [(seconds (1/100),-1)]))
    let examples = ["", "M400\nM400", "G4 P0\nG4 P10", "G1 X1 Y.5 E.01 F600",
            "G1 X1 Y2 F600\nG4 P10\nM400\nG1 X2 Y1 E.05\nM400", "G1 Z1 F60\nM400\nG1 Z0"]
        corpus = [Text.unwords ["G1 X" <> x,"Y.25 E.001 F" <> feed]
            <> "\nG4 P" <> delay <> "\nM400\nG1 X0 Y0 E0\nM400" |
            x <- [".125","1","20"], feed <- ["60","6000"], delay <- ["1","25"]]
    forM_ [(lowering,source) | lowering <- [P.IntegrateCoefficients,P.EndpointKnots], source <- examples ++ corpus] $ \(lowering,source) -> do
      track <- compileMode lowering source
      forM_ [Vector3 mempty mempty mempty,Vector3 a b mempty,Vector3 signed a b,Vector3 (a<>b) a mempty] $ \kernels -> do
        shaped <- right (H.shape H.ContinuousAnnotations kernels track)
        let placements = H.placements shaped
        check "one continuous placement" (length placements == 1)
        lead <- case placements of [p] -> pure (H.leadTime p); _ -> fail "placement count"
        forM_ (H.pieces shaped) $ \piece -> do
            let phase = H.polynomial piece
            forM_ [0,1/7,1/2,6/7,1] $ \fraction -> do
                let local = scale fraction (P.phaseDuration phase)
                    physical = add (H.begins piece) local
                    sourceTime = difference physical lead
                check "compiled polynomial equals independent convolution"
                    (P.sample phase local == Just (expected kernels track sourceTime))
            check "positive shaped interval" (P.phaseDuration phase > seconds 0)
        check "stationary exterior preserves initial and final position"
            (H.initialPosition shaped == P.initialPosition track && H.finalPosition shaped == P.finalPosition track)
        check "all completion markers remain explicitly nominal in continuous policy"
            (all ((== H.NominalBoundary) . H.meaning) (H.markers shaped)
            && length (H.markers shaped) == length [() | Located _ (P.Barrier _) <- P.events track])
        drained <- right (H.shape H.DrainAtBarriers kernels track)
        check "drain policy preserves markers as drain boundaries"
            (all ((== H.DrainedBoundary) . H.meaning) (H.markers drained)
            && length (H.markers drained) == length (H.markers shaped))
        forM_ [shaped,drained] $ \result -> do
            let ps = H.pieces result
            forM_ ps $ \piece -> do
                let phase = H.polynomial piece
                    end = add (H.begins piece) (P.phaseDuration phase)
                placement <- case [place | place <- H.placements result,
                        H.begins piece >= H.outputFrom place, end <= H.outputUntil place] of
                    place:_ -> pure place
                    [] -> fail "piece outside placements"
                let sourceStart = add (H.sourceFrom placement)
                        (difference (H.begins piece) (add (H.outputFrom placement) (H.leadTime placement)))
                    provenance = H.contributions piece
                forM_ provenance $ \(H.Contribution label offset _) -> check "contribution identifies its actual source interval or exterior"
                    (label == sourceAt track placement (add sourceStart offset))
                let weighted (H.Contribution _ offset pulseWeights) =
                        scale <$> pulseWeights <*> nominal track (max (H.sourceFrom placement)
                            (min (H.sourceUntil placement) (add sourceStart offset)))
                    reconstructed = foldl' (\p q -> add <$> p <*> q) (pure (millimetres 0)) (weighted <$> provenance)
                    weights = foldl' (\p q -> (+) <$> p <*> q) (pure 0)
                        ((\(H.Contribution _ _ w) -> w) <$> provenance)
                check "contribution metadata reconstructs the emitted position and unit mass"
                    (reconstructed == P.startsFrom phase && weights == pure 1)
                forM_ [0,1/7,1/2,6/7,1] $ \fraction -> do
                    let physical = add (H.begins piece) (scale fraction (P.phaseDuration phase))
                        time = add (H.sourceFrom placement) (difference physical (add (H.outputFrom placement) (H.leadTime placement)))
                        clipped t = nominal track (max (H.sourceFrom placement) (min (H.sourceUntil placement) t))
                        xyz t = let IR.XYZE px py pz _ = clipped t in Vector3 px py pz
                        Vector3 x y z = I.shapeVector kernels xyz time
                        IR.XYZE _ _ _ e = clipped time
                    check "each batch polynomial equals its independent rest-extended convolution"
                        (P.sample phase (scale fraction (P.phaseDuration phase)) == Just (IR.XYZE x y z e))
            forM_ (zip ps (drop 1 ps)) $ \(left,next) -> check "shaped pieces join exactly"
                (P.endsAtPosition (H.polynomial left) == P.startsFrom (H.polynomial next)
                && add (H.begins left) (P.phaseDuration (H.polynomial left)) == H.begins next)
            check "duration equals complete polynomial coverage"
                (foldr add (seconds 0) (P.phaseDuration . H.polynomial <$> ps) == H.duration result)
    integration a b signed
    putStrLn "shaped path: 288 lowering/program/kernel/policy cases, exact convolution, source attribution, rest extension, two barrier policies, schedule placements and actuator crossings passed"

integration :: I.Kernel -> I.Kernel -> I.Kernel -> IO ()
integration a b signed = do
    source <- compile "G1 X1 Y.5 F600\nM400\nG1 X2 Y1 F600\nM400"
    let kernels = Vector3 a b mempty
    continuous <- right (H.shape H.ContinuousAnnotations kernels source)
    drained <- right (H.shape H.DrainAtBarriers kernels source)
    check "draining prevents overlap across the completion boundary"
        (H.duration drained > H.duration continuous)
    let movingAt track marker = any (\piece ->
            let phase = H.polynomial piece
                local = difference (H.outputTime marker) (H.begins piece)
            in local >= seconds 0 && local < P.phaseDuration phase
                && any (/= millimetresPerSecond 0)
                    (advanceSpeed <$> P.phaseVelocity phase <*> P.phaseAcceleration phase <*> pure local)) (H.pieces track)
    check "a nominal barrier can occur during shaped motion"
        (any (movingAt continuous) (H.markers continuous))
    check "drained boundaries separate batches at rest"
        (not (any (movingAt drained) (H.markers drained)))
    pitch <- right (S.pitch (millimetres (1/80)))
    precision <- right (S.precision (seconds (1/1000000000)))
    forM_ [continuous,drained] $ \track -> do
        (events,cursor) <- right (H.steps M.CoreXY P.MotorA precision (S.grid pitch (millimetres 0) :: S.Grid Length Motor)
            (S.stepIndex 0) (K.printTime (seconds 10)) track)
        check "shaped CoreXY path reaches the original final actuator cell" (S.stepCount (S.index cursor) == 240)
        check "shaped step timeline includes support padding" (S.time cursor == K.printTime (add (seconds 10) (H.duration track)))
        check "step lowering retains barrier meaning"
            ([H.meaning marker | H.Boundary marker <- events] == map H.meaning (H.markers track))
        let checkOrder _ _ [] = pure ()
            checkOrder previous latest (event:rest) = case event of
                H.Crossing _ c -> do
                    check "crossings do not precede the preceding boundary" (S.earliest c >= previous)
                    checkOrder previous (max latest (S.latest c)) rest
                H.Boundary marker -> do
                    let time = K.printTime (add (seconds 10) (H.outputTime marker))
                    check "boundary follows all preceding crossing certificates" (time >= latest)
                    checkOrder time time rest
        checkOrder (K.printTime (seconds 10)) (K.printTime (seconds 10)) events
    overshootSource <- compile "G1 X1 F600\nM400"
    overshoot <- right (H.shape H.DrainAtBarriers (Vector3 signed mempty mempty) overshootSource)
    (signedEvents,signedCursor) <- right (H.steps M.Cartesian P.MotorA precision (S.grid pitch (millimetres 0) :: S.Grid Length Motor)
        (S.stepIndex 0) (K.printTime (seconds 10)) overshoot)
    check "signed kernels may reverse direction while retaining the final position"
        (any (\event -> case event of H.Crossing _ c -> S.direction c == S.Backward; _ -> False) signedEvents
        && S.stepCount (S.index signedCursor) == 80 && S.position signedCursor == millimetres 1)
