-- Author: Carter Schonwald
module MovingFrameLaws (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Fleetholm.Mechanics
import Fleetholm.Reference.Frame qualified as F
import Fleetholm.Reference.HeadFunction qualified as A
import Fleetholm.Reference.HeadKinematics (Jet (..))
import Fleetholm.Reference.Differentiation qualified as D
import Fleetholm.Reference.PointPath qualified as P
import Fleetholm.Reference.TimeLaw qualified as T
import Fleetholm.Vector (Vector3 (..))

data Tool
data Work
data World
data Observer

tool :: Floating a => a -> F.Transform Tool World a
tool s = A.pose (millimetres <$> Vector3 (100+10*s) (20*s) 30)
    (F.radians <$> Vector3 0 (0.4*s+0.1*s*s) 0)

work :: Floating a => a -> F.Transform Work World a
work s = F.compose (F.translation (F.vector (millimetres <$> Vector3 (5*s) (10*s*s) 0)))
    (F.rotation F.Z (F.radians (0.6*s)))

observer :: Floating a => a -> F.Transform World Observer a
observer s = F.compose (F.translation (F.vector (millimetres <$> Vector3 (20*s*s) (-30*s) (10*s))))
    (F.compose (F.rotation F.Z (F.radians (0.3*s))) (F.rotation F.Y (F.radians (0.1*s*s))))

tip :: Num a => F.Point Tool a
tip = F.point (millimetres <$> Vector3 0 0 (-50))

relativeTip :: Floating a => a -> Vector3 (Quantity Length a)
relativeTip = F.coordinates . relativePoint

relativePoint :: Floating a => a -> F.Point Work a
relativePoint s = F.applyPoint (F.relative (tool s) (work s)) tip

observedTip :: Floating a => a -> Vector3 (Quantity Length a)
observedTip s = F.coordinates (F.applyPoint
    (F.relative (F.compose (observer s) (tool s)) (F.compose (observer s) (work s))) tip)

-- Independently expanded point coordinates, without frame operations.
expandedTip :: Floating a => a -> Vector3 (Quantity Length a)
expandedTip s = millimetres <$> Vector3 (cos phi*x+sin phi*y) (-sin phi*x+cos phi*y) z
  where
    theta = 0.4*s+0.1*s*s
    phi = 0.6*s
    x = 100+5*s-50*sin theta
    y = 20*s-10*s*s
    z = 30-50*cos theta

observe :: Jet (Vector3 (Quantity Length Double)) -> [Double]
observe (Jet p dp ddp) = concatMap (map inMillimetres . toList) [p,dp,ddp]

check :: String -> [Double] -> [Double] -> IO ()
check label actual expected = unless
    (length actual == length expected && and (zipWith (\a b -> abs (a-b) < 1e-9) actual expected))
    (fail (label ++ ": " ++ show actual ++ " /= " ++ show expected))

run :: IO ()
run = do
    -- At s=0: u=(100,0,-20), u'=(-15,20,0), u''=(-10,-20,8).
    -- Applying Rz(-0.6s) adds first-order frame motion and the second-order
    -- cross term. Omitting 2 R' u' would give (-46,-20,8), not (-22,-2,8).
    check "moving tool/work derivative has frame motion and the mixed second-order term"
        (observe (A.differentiate relativeTip 0)) [100,0,-20,-15,-40,0,-22,-2,8]
    forM_ [0,0.25,0.5,0.75,1] $ \s -> do
        let composed = observe (A.differentiate relativeTip s)
        check "relative frame composition agrees with independently expanded coordinates"
            composed (observe (A.differentiateForward expandedTip s))
        check "a shared moving observer cancels through second derivatives"
            (observe (A.differentiate observedTip s)) composed
        check "nested forward AD agrees on the full moving-frame expression"
            (observe (A.differentiateForward observedTip s)) composed
    forM_ [D.Tower,D.NestedForward] $ \method -> do
        let sample = P.sample method relativePoint 0
            motion = P.retime (T.perSecond 0.5) (T.perSecondSquared 0.2) sample
        check "sample preserves a point value in the work frame"
            (map inMillimetres (toList (F.coordinates (P.pointValue sample)))) [100,0,-20]
        check "retiming produces velocity in millimetres per second"
            (map inMillimetresPerSecond (toList (F.components (P.velocity motion)))) [-7.5,-20,0]
        check "retiming produces acceleration with curvature and time-law terms"
            (map inMillimetresPerSecondSquared (toList (F.components (P.acceleration motion)))) [-8.5,-8.5,2]
        -- tau = t/(one second), s(tau)=0.5*tau+0.1*tau^2. Differentiating
        -- the complete composition independently checks the time chain rule.
        let composedTime = A.differentiate (\tau -> relativeTip (0.5*tau+0.1*tau*tau)) 0
        check "typed velocity agrees with differentiating the time composition"
            (map inMillimetresPerSecond (toList (F.components (P.velocity motion))))
            (map inMillimetres (toList (first composedTime)))
        check "typed acceleration agrees with differentiating the time composition"
            (map inMillimetresPerSecondSquared (toList (F.components (P.acceleration motion))))
            (map inMillimetres (toList (second composedTime)))
        let stopped = P.retime (T.perSecond 0) (T.perSecondSquared 0.2) sample
            reversed = P.retime (T.perSecond (-0.5)) (T.perSecondSquared 0) sample
        check "zero progress rate still permits tangential acceleration"
            (map inMillimetresPerSecondSquared (toList (F.components (P.acceleration stopped)))) [-3,-8,0]
        check "reversing progress reverses velocity"
            (map inMillimetresPerSecond (toList (F.components (P.velocity reversed)))) [7.5,20,0]
        check "reversing progress preserves the curvature acceleration contribution"
            (map inMillimetresPerSecondSquared (toList (F.components (P.acceleration reversed)))) [-5.5,-0.5,2]
    putStrLn "moving frames: analytic mixed-term witness, expanded coordinates and moving-observer invariance passed"
