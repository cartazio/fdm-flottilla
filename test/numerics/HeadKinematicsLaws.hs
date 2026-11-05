-- Author: Carter Schonwald
module HeadKinematicsLaws (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Fleetholm.Mechanics
import Fleetholm.Reference.HeadKinematics qualified as K
import Fleetholm.Reference.HeadFunction qualified as A
import Fleetholm.Vector (Vector3 (..))
import HeadFixture (angles, tip, configuration, path, framePath, fixedTipSlides)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
near :: Double -> [Double] -> [Double] -> Bool
near tolerance a b = length a == length b && and (zipWith (\x y -> abs (x-y) <= tolerance) a b)
observe :: K.Jet (Vector3 (Quantity Length Double)) -> [Double]
observe (K.Jet p dp ddp) = concatMap (map inMillimetres . toList) [p,dp,ddp]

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
            let differentiated = A.differentiate (path tool) s
            check "AD of the ordinary mechanism agrees with the explicit second-order witness"
                (near 1e-9 (observe direct) (observe differentiated))
            check "nested forward AD agrees with explicit second-order propagation"
                (near 1e-9 (observe direct) (observe (A.differentiateForward (path tool) s)))
            check "full frame composition agrees with direct vector action through second derivatives"
                (near 1e-9 (observe direct) (observe (A.differentiate (framePath tool) s)))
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
    forM_ [0,0.25,0.5,0.75,1] $ \s -> do
        let automatic = A.differentiate fixedTipSlides s
            explicit = K.slides <$> joints s
        check "AD differentiates compensation including slide curvature"
            (near 1e-9 (observe automatic) (observe explicit))
        check "nested forward AD differentiates slide compensation"
            (near 1e-9 (observe (A.differentiateForward fixedTipSlides s)) (observe explicit))
    check "constant paths have zero first and second derivative"
        (near 0 (observe (A.differentiate (const (millimetres <$> Vector3 2 3 4)) 0)) [2,3,4,0,0,0,0,0,0])
    check "nested forward AD of a constant path"
        (near 0 (observe (A.differentiateForward (const (millimetres <$> Vector3 2 3 4)) 0)) [2,3,4,0,0,0,0,0,0])
    putStrLn "head kinematics: 15 multi-axis AD/explicit derivative cases, cross-method compensation, finite differences, constant path and retiming passed"
    putStrLn ("fixed TCP witness: linear velocity mm/s = " ++ show (fmap inMillimetresPerSecond (K.linearVelocity initial))
        ++ "; acceleration mm/s^2 = " ++ show (fmap inMillimetresPerSecondSquared (K.linearAcceleration initial)))
