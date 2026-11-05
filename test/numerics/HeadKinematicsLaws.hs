-- Author: Carter Schonwald
module HeadKinematicsLaws (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Fleetholm.Mechanics
import Fleetholm.Reference.HeadKinematics qualified as K
import Fleetholm.Vector (Vector3 (..))

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
near :: Double -> [Double] -> [Double] -> Bool
near tolerance a b = length a == length b && and (zipWith (\x y -> abs (x-y) <= tolerance) a b)
observe :: K.Jet (Vector3 (Quantity Length Double)) -> [Double]
observe (K.Jet p dp ddp) = concatMap (map inMillimetres . toList) [p,dp,ddp]

angles :: Double -> K.Jet (Vector3 K.Angle)
angles s = fmap (fmap K.radians) $ K.Jet
    (Vector3 (0.2+0.3*s+0.1*s*s) (-0.4+0.6*s-0.2*s*s) (0.7-0.5*s+0.3*s*s))
    (Vector3 (0.3+0.2*s) (0.6-0.4*s) (-0.5+0.6*s))
    (Vector3 0.2 (-0.4) 0.6)

tip :: Double -> K.Jet (Vector3 (Quantity Length Double))
tip s = fmap (fmap millimetres) $ K.Jet
    (Vector3 (100+20*s+3*s*s) (50-5*s) (30+2*s*s))
    (Vector3 (20+6*s) (-5) (4*s))
    (Vector3 6 0 4)

configuration :: Double -> K.Jet K.Configuration
configuration s = case (tip s,angles s) of
    (K.Jet p dp ddp,K.Jet a da dda) -> K.Jet (K.Configuration p a) (K.Configuration dp da) (K.Configuration ddp dda)

run :: IO ()
run = do
    -- Independent factorization checks over physical tool lengths, with all
    -- three rotations varying. Tolerance is numerical agreement, not accuracy
    -- of a real machine, calibration, or a production error budget.
    forM_ [50,100,200] $ \tool ->
        forM_ [0,0.25,0.5,0.75,1] $ \s -> do
            let direct = K.toolTip K.ClosedForm (millimetres tool) (configuration s)
                composed = K.toolTip K.JointComposition (millimetres tool) (configuration s)
            check "closed-form and joint composition agree through second derivatives"
                (near 1e-9 (observe direct) (observe composed))
            forM_ [(K.ClosedForm,K.JointComposition),(K.JointComposition,K.ClosedForm)] $ \(inverse,forward) -> do
                let joints = K.compensate inverse (millimetres tool) (tip s) (angles s)
                check "cross-method compensation recovers position and its derivatives"
                    (near 1e-9 (observe (K.toolTip forward (millimetres tool) joints)) (observe (tip s)))
            -- Differences use only position samples, independently of both
            -- implementations' derivative propagation formulas.
            let sample x = map inMillimetres . toList . K.value $
                    K.toolTip K.JointComposition (millimetres tool) (configuration x)
                delta h = zipWith (\a b -> (a-b)/(2*h)) (sample (s+h)) (sample (s-h))
                curvature h = zipWith3 (\a b c -> (a-2*b+c)/(h*h)) (sample (s+h)) (sample s) (sample (s-h))
            check "first derivatives agree with independent centered differences"
                (near 1e-5 (map inMillimetres (toList (K.first direct))) (delta 1e-4))
            check "second derivatives agree with independent centered differences"
                (near 1e-3 (map inMillimetres (toList (K.second direct))) (curvature 1e-3))
    let zero = fmap millimetres (Vector3 0 0 0)
        fixed = K.Jet (fmap millimetres (Vector3 200 150 50)) zero zero
        tilt s = fmap (fmap K.radians) (K.Jet (Vector3 0 (pi*s/2) 0) (Vector3 0 (pi/2) 0) (Vector3 0 0 0))
        joints s = K.compensate K.JointComposition (millimetres 100) fixed (tilt s)
        initial = K.retime (K.perSecond 0.5) (K.perSecondSquared 0.2) (joints 0)
    forM_ [0,0.25,0.5,0.75,1] $ \s ->
        check "tool tip remains fixed while the slides compensate the changing head orientation"
            (near 1e-9 (observe fixed) (observe (K.toolTip K.ClosedForm (millimetres 100) (joints s))))
    check "zero TCP displacement does not erase required linear joint speed"
        (near 1e-9 (map inMillimetresPerSecond (toList (K.linearVelocity initial))) [25*pi,0,0])
    check "retiming includes both tangential and curvature acceleration"
        (near 1e-9 (map inMillimetresPerSecondSquared (toList (K.linearAcceleration initial))) [10*pi,0,-25*pi*pi/4])
    check "rotary time derivatives retain angular units"
        (near 1e-12 (map K.inRadiansPerSecond (toList (K.rotaryVelocity initial))) [0,pi/4,0]
            && near 1e-12 (map K.inRadiansPerSecondSquared (toList (K.rotaryAcceleration initial))) [0,pi/10,0])
    putStrLn "head kinematics: 15 multi-axis derivative cases, cross-method compensation, finite differences and retiming passed"
    putStrLn ("fixed TCP witness: linear velocity mm/s = " ++ show (fmap inMillimetresPerSecond (K.linearVelocity initial))
        ++ "; acceleration mm/s^2 = " ++ show (fmap inMillimetresPerSecondSquared (K.linearAcceleration initial)))
