{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module ShaperConfiguration (run) where

import Control.Monad (forM_, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Ratio ((%))
import Data.Text qualified as T
import Fleetholm.Config.Klipper qualified as Config
import Fleetholm.Diagnostic qualified as D
import Fleetholm.Host.Configuration.Shaper qualified as ConfigShaper
import Fleetholm.Mechanics
import Fleetholm.Motion.InputShaper qualified as Shaper
import Fleetholm.Vector (Vector3 (..))
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

report :: D.Report a -> IO a
report (D.Report _ result) = either (fail . show) pure result

readConfig :: T.Text -> IO (Vector3 Shaper.Kernel)
readConfig text = report (Config.parse "shaper.cfg" text) >>= report . ConfigShaper.shapers

type Pair = (Integer,Integer)
type Triple a = (a,a,a)
type Reference = ([[(Pair,Pair)]],Triple Pair,[(Pair,Pair,Pair,Triple Pair)],[(Double,Double)],[(Pair,[Double])])

run :: IO ()
run = do
    absent <- readConfig "[printer]\n"
    defaults <- readConfig "[input_shaper]\n"
    check "absent and default shaper configuration are identity on all axes"
        (absent == Vector3 mempty mempty mempty && defaults == absent)
    Vector3 x y z <- readConfig "[input_shaper]\nshaper_type: zv\nshaper_freq_x: 40\ndamping_ratio_x: 0\nshaper_type_y: zvd\nshaper_freq_y: 40\ndamping_ratio_y: 0\nshaper_freq_z: 0\n"
    let close actual expected = length actual == length expected
            && and [abs (inSeconds (difference t u)) < 1e-15 && w == v | ((t,w),(u,v)) <- zip actual expected]
    check "undamped ZV has a half-period separation" (close (Shaper.impulses x) [(seconds (-1/160),1/2),(seconds (1/160),1/2)])
    check "axis-specific type overrides the common preset"
        (close (Shaper.impulses y) [(seconds (-1/80),1/4),(seconds 0,1/2),(seconds (1/80),1/4)] && z == mempty)
    onlyZ <- readConfig "[input_shaper]\nshaper_type_z: zv\nshaper_freq_z: 40\ndamping_ratio_z: 0\n"
    check "the pinned configuration surface also enables Z shaping" (onlyZ == Vector3 mempty mempty x)
    -- Existing native-oracle fixtures contain six layout/recipe records per
    -- preset, after three custom kernels. Their generator fixes this order.
    rows <- filter (not . T.isPrefixOf "#") . T.lines . T.pack <$> readFile
        "research/generated/shaper_reference_v1_20261105T005420NYC_2ab2c40829b0.txt"
    records <- traverse (maybe (fail "invalid shaper oracle fixture") pure . readMaybe . T.unpack) rows :: IO [Reference]
    let presets = [(name,frequency,damping) | name <- ["zv","zvd","mzv","ei","2hump_ei","3hump_ei"],
            (frequency,damping) <- [(60,0),(60,0.1),(100,0.2)] :: [(Double,Double)]]
        observations = [record | (i,record) <- zip [0 :: Int ..] records, i >= 18 && i `mod` 6 == 0]
        fraction (n,d) = n % d
    check "preset oracle inventory is complete" (length records == 126 && length observations == length presets)
    forM_ (zip presets observations) $ \((name,frequency,damping),(axes,_,_,_,_)) -> do
        Vector3 actual _ _ <- readConfig (T.unlines ["[input_shaper]","shaper_type: " <> name,
            "shaper_freq_x: " <> T.pack (show frequency),"damping_ratio_x: " <> T.pack (show damping)])
        expected <- case axes of
            (pulse:pulses):_ -> either (fail . show) pure (Shaper.kernel
                (fmap (\(t,a) -> (seconds (fraction t),fraction a)) (pulse :| pulses)))
            _ -> fail "missing oracle impulses"
        let a = Shaper.impulses actual
            b = Shaper.impulses expected
        check ("configured preset agrees with upstream impulse construction: " ++ T.unpack name)
            (length a == length b && and [abs (inSeconds (difference t u)) < 1e-13 && abs (w-v) < 1e-12
                | ((t,w),(u,v)) <- zip a b])
        check "preset kernel retains unit mass, zero first moment and convexity"
            (sum (map snd a) == 1 && sum [inSeconds t * w | (t,w) <- a] == 0 && Shaper.isConvex actual)
    forM_ ["ei","2hump_ei","3hump_ei"] $ \name -> do
        document <- report (Config.parse "shaper.cfg" ("[input_shaper]\nshaper_type: " <> name <> "\ndamping_ratio_x: 0.5\n"))
        check "preset damping bounds apply even when frequency is zero"
            (case ConfigShaper.shapers document of D.Report _ (Left _) -> True; _ -> False)
    invalid <- report (Config.parse "shaper.cfg" "[input_shaper]\nshaper_freq_x: -1\ndamping_ratio_y: -0.1\nshaper_type_z: unknown\n")
    check "independent axis errors accumulate with source locations"
        (case ConfigShaper.shapers invalid of
            D.Report _ (Left errors) -> map (D.sourceLine . D.source . D.diagnosticSpan) (NE.toList errors) == [2,3,4]
            _ -> False)
    parameterized <- report (Config.parse "shaper.cfg" "[input_shaper]\nshaper_type: mzv(n=5)\n")
    check "parameterized presets are explicitly rejected, not interpreted as defaults"
        (case ConfigShaper.shapers parameterized of
            D.Report _ (Left errors) -> all ((== "unsupported-shaper") . D.diagnosticCode) errors
            _ -> False)
    putStrLn "shaper configuration: six presets match upstream impulses; axis overrides, units and diagnostics passed"
