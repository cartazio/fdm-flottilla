{-# LANGUAGE OverloadedStrings #-}
-- Klipper preset names and formulae are configuration chrome, not kernel IR.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.Shaper (shapers) where

import Control.Applicative ((<|>))
import Data.List.NonEmpty (NonEmpty (..))
import Fleetholm.Config.Klipper qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Field
import Fleetholm.Mechanics
import Fleetholm.Motion.InputShaper qualified as S
import Fleetholm.Vector (Vector3 (..))

data Preset = ZV | ZVD | MZV | EI | TwoHumpEI | ThreeHumpEI

-- All three axes are configurable in the pinned host. Absence of the section
-- gives identity kernels; an existing section defaults to disabled MZV.
shapers :: C.Document -> Report (Vector3 S.Kernel)
shapers document = runValidation (Vector3 <$> axis "x" <*> axis "y" <*> axis "z")
  where
    number = decimalField document "input_shaper"
    at = optionLocation document "input_shaper"
    selected axisName = case C.option "input_shaper" ("shaper_type_" <> axisName) document
            <|> C.option "input_shaper" "shaper_type" document of
        Nothing -> pure MZV
        Just (Located loc name) -> case name of
            "zv" -> pure ZV
            "zvd" -> pure ZVD
            "mzv" -> pure MZV
            "ei" -> pure EI
            "2hump_ei" -> pure TwoHumpEI
            "3hump_ei" -> pure ThreeHumpEI
            _ -> failure loc "unsupported-shaper" "expected a plain zv, zvd, mzv, ei, 2hump_ei or 3hump_ei preset"
    axis axisName = fromReport $ case runValidation ((,,) <$> selected axisName
            <*> number ("shaper_freq_" <> axisName) (>= 0) (Just 0)
            <*> number ("damping_ratio_" <> axisName) (\d -> d >= 0 && d <= 0.99) (Just 0.1)) of
        Report notices (Left problems) -> Report notices (Left problems)
        Report notices (Right (preset,frequency,damping)) -> Report notices (complete axisName preset frequency damping)
    complete axisName preset frequency damping
        | damping > maxDamping preset = Left (Diagnostic Error (at ("damping_ratio_" <> axisName))
            "invalid-damping-ratio" "damping ratio exceeds the selected preset's supported range" :| [])
        | frequency == 0 = Right mempty
        | otherwise = case makeKernel (pulses preset (seconds (1 / frequency)) damping) of
            Just result -> Right result
            Nothing -> Left (Diagnostic Error (at ("shaper_freq_" <> axisName))
                "unrepresentable-shaper" "preset produced nonfinite delays or invalid impulse weights" :| [])

maxDamping :: Preset -> Double
maxDamping EI = 0.4
maxDamping TwoHumpEI = 0.3
maxDamping ThreeHumpEI = 0.2
maxDamping _ = 0.99

-- The frequency boundary has already become a typed period. These approximate
-- preset calculations follow the pinned shaper_defs.py; the MZV default uses
-- its three-pulse closed form instead of solving an overdetermined system.
pulses :: Preset -> Quantity Time Double -> Double -> NonEmpty (Quantity Time Double,Double)
pulses preset period damping = case preset of
    ZV -> (seconds 0,1) :| [(scale 0.5 dampedPeriod,k)]
    ZVD -> (seconds 0,1) :| [(scale 0.5 dampedPeriod,2*k),(dampedPeriod,k*k)]
    MZV -> let a = 1 - sqrt 0.5
               km = exp (-0.75 * damping * pi / df)
           in (seconds 0,a) :| [(scale 0.375 dampedPeriod,(sqrt 2 - 1)*km),
                               (scale 0.75 dampedPeriod,a*km*km)]
    EI -> let tolerance = 0.05
              a1 = (0.24968 + 0.24961*tolerance) + ((0.80008 + 1.23328*tolerance)
                    + (0.49599 + 3.17316*tolerance)*damping)*damping
              a3 = (0.25149 + 0.21474*tolerance) + ((-0.83249 + 1.41498*tolerance)
                    + (0.85181 - 4.90094*tolerance)*damping)*damping
              t2 = 0.4999 + ((0.46159 + 8.57843*tolerance)*tolerance
                    + ((4.26169 - 108.644*tolerance)*tolerance
                    + (1.75601 + 336.989*tolerance)*tolerance*damping)*damping)*damping
          in (seconds 0,a1) :| [(scale t2 dampedPeriod,1-a1-a3),(dampedPeriod,a3)]
    TwoHumpEI -> expansion
        (([0,0,0,0],[0.16054,0.76699,2.26560,-1.22750]) :|
         [([0.49890,0.16270,-0.54262,6.16180],[0.33911,0.45081,-2.58080,1.73650]),
          ([0.99748,0.18382,-1.58270,8.17120],[0.34089,-0.61533,-0.68765,0.42261]),
          ([1.49920,-0.09297,-0.28338,1.85710],[0.15997,-0.60246,1.00280,-0.93145])])
    ThreeHumpEI -> expansion
        (([0,0,0,0],[0.11275,0.76632,3.29160,-1.44380]) :|
         [([0.49974,0.23834,0.44559,12.4720],[0.23698,0.61164,-2.57850,4.85220]),
          ([0.99849,0.29808,-2.36460,23.3990],[0.30008,-0.19062,-2.14560,0.13744]),
          ([1.49870,0.10306,-2.01390,17.0320],[0.23775,-0.73297,0.46885,-2.08650]),
          ([1.99960,-0.28231,0.61536,5.40450],[0.11244,-0.45439,0.96382,-1.46000])])
  where
    df = sqrt (1 - damping*damping)
    k = exp (-damping*pi/df)
    dampedPeriod = scale (1/df) period
    polynomial = foldr (\coefficient rest -> coefficient + damping*rest) 0
    expansion = fmap (\(times,weights) -> (scale (polynomial times) period,polynomial weights))

-- Exact encoding preserves the approximate coefficients we computed. Kernel
-- normalization/centering is then exact, not a claim of exact resonance data.
makeKernel :: NonEmpty (Quantity Time Double,Double) -> Maybe S.Kernel
makeKernel values = do
    encoded <- traverse (\(delay,weight) -> do
        time <- exactEncoding delay
        if inSeconds delay < 0 || isNaN weight || isInfinite weight || weight < 0
            then Nothing else Just (time,toRational weight)) values
    either (const Nothing) Just (S.kernel encoded)
