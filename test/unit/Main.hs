module Main (main) where

import Fleetholm.Reference.Lookahead qualified as L
import Control.Monad (forM_, unless)
import Data.Maybe (mapMaybe)
import DiagnosticLaws qualified
import CompositionLaws qualified
import ThermalLaws qualified
import MechanicsLaws qualified
import TrajectoryLaws qualified
import WindowLaws qualified
import JunctionLaws qualified
import ExtrusionLaws qualified
import MotionLaws qualified
import EnvelopeLaws qualified
import CompileLaws qualified
import PathLaws qualified
import ShapedPathLaws qualified
import MotionAuditLaws qualified
import MachineLaws qualified
import PressureLaws qualified
import PressurePolynomialLaws qualified
import PressurePathLaws qualified
import PressureAuditLaws qualified
import PolynomialLaws qualified
import PolynomialStepsLaws qualified
import ShaperLaws qualified
import HistoryLaws qualified
import OpacityLaws qualified
import ClockLaws qualified
import ClockBoundsLaws qualified
import ClockTrackingLaws qualified
import StepsLaws qualified
import StepProgressLaws qualified
import PulseLaws qualified
import CompressionLaws qualified
import WireLaws qualified
import DeliveryLaws qualified
import DispatchLaws qualified
import TransmissionLaws qualified
import ReliableLaws qualified
import StreamLaws qualified
import RoundTripLaws qualified
import ReplayLaws qualified
import RetryLaws qualified
import LinkLaws qualified
import OutboxLaws qualified
import ReservationLaws qualified

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

wordsOf :: Int -> [a] -> [[a]]
wordsOf 0 _ = [[]]
wordsOf n alphabet = [x : xs | x <- alphabet, xs <- wordsOf (n - 1) alphabet]

main :: IO ()
main = do
    StepProgressLaws.run
    ReservationLaws.run
    ClockTrackingLaws.run
    OutboxLaws.run
    PressureAuditLaws.run
    PolynomialLaws.run
    PolynomialStepsLaws.run
    PressurePathLaws.run
    PressurePolynomialLaws.run
    MotionAuditLaws.run
    ShapedPathLaws.run
    PathLaws.run
    LinkLaws.run
    RetryLaws.run
    ReplayLaws.run
    RoundTripLaws.run
    StreamLaws.run
    ReliableLaws.run
    TransmissionLaws.run
    DispatchLaws.run
    DeliveryLaws.run
    WireLaws.run
    CompressionLaws.run
    PulseLaws.run
    StepsLaws.run
    ClockBoundsLaws.run
    ClockLaws.run
    OpacityLaws.run
    HistoryLaws.run
    ShaperLaws.run
    PressureLaws.run
    MachineLaws.run
    CompileLaws.run
    EnvelopeLaws.run
    MotionLaws.run
    ExtrusionLaws.run
    JunctionLaws.run
    WindowLaws.run
    TrajectoryLaws.run
    MechanicsLaws.run
    ThermalLaws.run
    CompositionLaws.run
    DiagnosticLaws.run
    let alphabet :: [(Rational, Rational)]
        alphabet = [(cap, budget) | cap <- [0, 2, 5], budget <- [0, 1, 3]]
        limits = mapMaybe (uncurry L.mkLimit) alphabet
    check "negative cap rejected" (L.mkLimit (-1) 0 == Nothing)
    check "negative budget rejected" (L.mkLimit 1 (-1) == Nothing)
    forM_ [(a, b, c) | a <- limits, b <- limits, c <- limits] $ \(a, b, c) -> do
        check "composition associative" ((a <> b) <> c == a <> (b <> c))
        check "left identity" (mempty <> a == a)
        check "right identity" (a <> mempty == a)
        forM_ [0 .. 8] $ \exit ->
            check "composition denotes function composition"
                (L.apply (a <> b) exit == L.apply a (L.apply b exit))
    let cases = concatMap (`wordsOf` alphabet) [0 .. 4]
    forM_ cases $ \pairs -> do
        let xs = mapMaybe (uncurry L.mkLimit) pairs
        forM_ [0, 1, 7] $ \exit -> do
            let expected = scanr (\(cap, budget) next -> min cap (next + budget)) exit pairs
                packed = [(fromRational cap, fromRational budget) | (cap, budget) <- pairs]
            check "direct scan matches independent recurrence" (L.scanBounds xs exit == expected)
            check "suffix summaries match direct scan" (L.summaryBounds xs exit == expected)
            check "packed array scan matches exact arithmetic on integral cases"
                (L.packedBounds packed (fromRational exit) == Right (map fromRational expected))
            forM_ [0 .. length xs] $ \cut -> do
                let (prefix, suffix) = splitAt cut xs
                    fromSuffix = L.apply (foldMap id suffix) exit
                check "block summary preserves prefix boundary"
                    (L.apply (foldMap id prefix) fromSuffix == L.apply (foldMap id xs) exit)
    check "nonfinite terminal rejected" (L.packedBounds [] (0 / 0) == Left L.NonFinite)
    check "nonfinite cap rejected" (L.packedBounds [(1 / 0, 1)] 0 == Left L.NonFinite)
    check "negative packed budget rejected" (L.packedBounds [(2, -1)] 0 == Left L.Negative)
    -- Defensive rejection only; this out-of-domain magnitude is not evidence
    -- for choosing a physical representation or restricting optimizations.
    check "addition overflow rejected" (L.packedBounds [(1, 1.7e308)] 1.7e308 == Left L.Overflow)
    check "future constraint affects earlier move"
        (L.scanBounds (mapMaybe (uncurry L.mkLimit) [(100, 1), (100, 1)]) 0 == [2, 1, 0])
    putStrLn ("lookahead: algebra, " ++ show (length cases * 3)
        ++ " path/terminal cases, all split points, rejection and propagation cases passed")
