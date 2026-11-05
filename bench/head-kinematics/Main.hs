{-# LANGUAGE BangPatterns #-}
-- A forced workload probe, not a latency guarantee. Author: Carter Schonwald
module Main (main) where

import Control.Exception (evaluate)
import Control.Monad (forM_, unless)
import Fleetholm.Mechanics
import Fleetholm.Reference.HeadFunction qualified as A
import Fleetholm.Reference.HeadKinematics qualified as K
import Fleetholm.Vector (Vector3)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (allocated_bytes, getRTSStats, getRTSStatsEnabled)
import HeadFixture (configuration, path)
import System.Environment (getArgs)
import System.Mem (performGC)
import Text.Read (readMaybe)

type Result = K.Jet (Vector3 (Quantity Length Double))

-- A strict fold forces every component, including second derivatives.
checksum :: Result -> Double
checksum (K.Jet p dp ddp) = total p + total dp + total ddp
  where total = foldl' (\acc q -> acc + inMillimetres q) 0

-- Vary progress on every call; don't benchmark repeated access to one result.
-- NOINLINE keeps the harness boundary consistent across implementations.
{-# NOINLINE workload #-}
workload :: Int -> (Double -> Result) -> Double
workload count f = loop 0 0
  where
    loop !i !acc
        | i == count = acc
        | otherwise = loop (i+1) (acc + checksum (f (fromIntegral (i `mod` 1001) / 1000)))

main :: IO ()
main = do
    args <- getArgs
    count <- case args of
        [] -> pure 200000
        [arg] | Just n <- readMaybe arg, n > 0 -> pure n
        _ -> fail "usage: head-kinematics [positive iteration count]"
    enabled <- getRTSStatsEnabled
    unless enabled (fail "RTS allocation statistics required; run with +RTS -T")
    let cases =
            [ ("explicit-closed", \s -> K.toolTip K.ClosedForm (millimetres 100) (configuration s))
            , ("explicit-composed", \s -> K.toolTip K.JointComposition (millimetres 100) (configuration s))
            , ("ad-tower-composed", A.differentiate (path 100))
            , ("ad-forward-composed", A.differentiateForward (path 100)) ]
    putStrLn "method,trial,evaluations,ns_per_evaluation,allocated_bytes_per_evaluation,checksum"
    -- Reverse the order on alternate trials to expose simple ordering effects.
    forM_ [1..4 :: Int] $ \trial ->
        forM_ (if even trial then reverse cases else cases) $ \(label,f) -> do
            _ <- evaluate (workload 1000 f)
            performGC
            before <- getRTSStats
            start <- getMonotonicTimeNSec
            result <- evaluate (workload count f)
            stop <- getMonotonicTimeNSec
            performGC
            after <- getRTSStats
            let ns = fromIntegral (stop-start) / fromIntegral count :: Double
                bytes = fromIntegral (allocated_bytes after-allocated_bytes before) / fromIntegral count :: Double
            putStrLn (label ++ "," ++ show trial ++ "," ++ show count ++ "," ++ show ns ++ "," ++ show bytes ++ "," ++ show result)
