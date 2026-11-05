-- Author: Carter Schonwald
module MechanicsLaws (run) where

import Fleetholm.Reference.Braking qualified as B
import Fleetholm.Mechanics
import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import Data.Ratio ((%))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

must :: String -> Maybe a -> IO a
must label = maybe (fail label) pure

run :: IO ()
run = do
    check "explicit length conversion" ((metres (1 % 1000 :: Rational)) == millimetres 1)
    check "area conversion squares length scaling"
        (squareLength (metres (1 % 1000 :: Rational)) == squareMillimetres 1)
    check "same-dimension ratio is independent of chosen length unit"
        (ratio (metres (1 % 1000 :: Rational)) (millimetres 2) == 1 % 2)
    check "representation conversion retains the dimension"
        (approximate (millimetres (3 % 2)) == Just (millimetres (1.5 :: Double)))
    let a = millimetresPerSecondSquared (3000 :: Rational)
        d = millimetres 15
        v = millimetresPerSecond 300
    check "2ad and v squared have the same dimension and value"
        (brakingBudget a d == squareSpeed v)
    check "stopping distance has length dimension" (stoppingDistance (squareSpeed v) a == millimetres 15)
    -- Workload scale is from pinned printer-creality-ender3-v2-2020.cfg:
    -- v<=300 mm/s, a<=3000 mm/s^2, local lengths<=235 mm.
    -- These are scalar braking inputs, not a complete feasible trajectory.
    segments <- traverse (\(speed,accel,distance) -> must "segment" $
        B.segment (millimetresPerSecond speed) (millimetresPerSecondSquared accel) (millimetres distance))
        [(speed,accel,distance) | speed <- [0,5,25,300], accel <- [100,3000], distance <- [0,1%1000,1,235]]
    exits <- traverse (must "exit" . B.boundary . millimetresPerSecond) [0,5,25,300]
    forM_ segments $ \segment -> do
        let normalized = B.summarize segment
        check "normalization stores no budget above its cap"
            (case B.inspect normalized of Just (cap,budget) -> budget >= squareSpeed (millimetresPerSecond 0) && budget <= cap; _ -> False)
        forM_ exits $ \exit ->
            check "normalized transfer preserves physical recurrence"
                (B.apply normalized exit == B.step segment exit)
    let examples = take 12 (drop 8 segments)
    forM_ [(x,y,z) | x <- examples,y <- examples,z <- examples] $ \(x,y,z) -> do
        let sx = B.summarize x; sy = B.summarize y; sz = B.summarize z
        check "exact normalized summary associative" ((sx <> sy) <> sz == sx <> (sy <> sz))
        check "exact normalized identity" (mempty <> sx == sx && sx <> mempty == sx)
        forM_ exits $ \exit ->
            check "summary composition preserves order"
                (B.apply (sx <> sy <> sz) exit == B.step x (B.step y (B.step z exit)))
    short <- must "short segment" (B.segment (millimetresPerSecond 300)
        (millimetresPerSecondSquared 100) (millimetres (1%1000)))
    let long = replicate 4096 short
    forM_ exits $ \exit -> do
        check "long summary retains exact endpoint bound"
            (B.apply (foldMap B.summarize long) exit == foldr B.step exit long)
        forM_ [1,7,64,1023,4096] $ \cut -> do
            let (left,right) = splitAt cut long
            check "partitioning preserves exact transfer"
                (foldMap B.summarize left <> foldMap B.summarize right == foldMap B.summarize long)
    check "negative segment length rejected"
        (B.segment v a (millimetres (-1)) == Nothing)
    check "negative boundary speed rejected" (B.boundary (millimetresPerSecond (-1)) == Nothing)
    forM_ ["MixedDimensions", "CoercedDimensions"] $ \name -> do
        (exit,_,errors) <- readProcessWithExitCode "ghc"
            ["-v0","-fno-code","-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference","test/compile-fail/" ++ name ++ ".hs"] ""
        check ("GHC rejects " ++ name)
            (exit /= ExitSuccess && "Couldn't match type" `isInfixOf` errors
                && "Speed" `isInfixOf` errors && "Length" `isInfixOf` errors)
    putStrLn "mechanics: coherent 2ad/v^2 units, exact normalized braking, physical-scale inputs and partition laws"
    putStrLn "mechanics: GHC rejects mixed dimensions and cross-dimension coerce; no floating-point equivalence claim"
