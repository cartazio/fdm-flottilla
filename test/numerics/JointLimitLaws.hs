-- Author: Carter Schonwald
module JointLimitLaws (run) where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Fleetholm.Mechanics
import Fleetholm.Reference.Differentiation (Jet (..))
import Fleetholm.Reference.Differentiation qualified as D
import Fleetholm.Reference.HeadFunction qualified as H
import Fleetholm.Reference.HeadKinematics qualified as K
import Fleetholm.Reference.JointLimits qualified as J
import Fleetholm.Reference.TimeLaw qualified as T
import Fleetholm.Vector (Vector3 (..))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)

run :: IO ()
run = do
    let linear key first second speed acceleration = J.Linear key
            (J.Limits (millimetresPerSecond speed) (millimetresPerSecondSquared acceleration))
            (millimetres <$> Jet 0 first second)
        rotary key first second speed acceleration = J.Rotary key
            (J.Limits (radiansPerSecond speed) (radiansPerSecondSquared acceleration))
            (radians <$> Jet 0 first second)
    negative <- either (fail . show) pure (J.atRate (T.perSecond 2) (linear "negative" (-2) 3 100 10 :| []))
    check "negative path derivative reverses the inequality endpoints"
        (case J.rangeBounds negative of
            Just (lower,upper) -> T.inPerSecondSquared (J.boundValue lower) == 1
                && T.inPerSecondSquared (J.boundValue upper) == 11
            _ -> False)
    forM_ [-3,-1,0,1,3] $ \first -> forM_ [-4,0,4] $ \second ->
        forM_ [-2,0,0.5,2] $ \rate -> forM_ [2,5] $ \limit ->
            forM_ [linear "slide" first second 100 limit,rotary "rotary" first second 100 limit] $ \joint -> do
                let result = J.atRate (T.perSecond rate) (joint :| [])
                forM_ [-10,-2,0,2,10] $ \acceleration ->
                    check "feasible range agrees with substituting into the joint acceleration inequality"
                        (either (const False) (J.allows (T.perSecondSquared acceleration)) result
                            == (abs (first*acceleration+second*rate*rate) <= limit))
    let conflict = J.atRate (T.perSecond 1)
            (linear "positive-curvature" 1 10 100 1 :| [linear "negative-curvature" 1 (-10) 100 1])
    check "incompatible intervals retain both limiting joints"
        (case conflict of
            Left (J.NoCommonAcceleration lower upper :| []) ->
                J.boundJoint lower == "negative-curvature" && J.boundJoint upper == "positive-curvature"
            _ -> False)
    stationary <- either (fail . show) pure (J.atRate (T.perSecond 10) (linear "stationary" 0 0 0 0 :| []))
    check "stationary joint imposes no artificial progress acceleration cap"
        (J.rangeBounds stationary == Nothing && J.allows (T.perSecondSquared 2) stationary)
    check "invalid inputs accumulate across linear and rotary joints"
        (case J.atRate (T.perSecond 1)
            (linear "bad-slide" (0/0) 0 (-1) 2 :| [rotary "bad-rotary" 0 (1/0) 1 (-2)]) of
            Left problems -> case NE.toList problems of
                [J.InvalidJointInput "bad-slide" J.FirstDerivative _,
                 J.InvalidJointInput "bad-slide" J.MaximumSpeed _,
                 J.InvalidJointInput "bad-rotary" J.SecondDerivative _,
                 J.InvalidJointInput "bad-rotary" J.MaximumAcceleration _] -> True
                _ -> False
            _ -> False)
    check "a nonfinite progress query is rejected"
        (case J.atRate (T.perSecond (1/0)) (linear "slide" 1 0 1 1 :| []) of
            Left (J.NonFiniteProgressRate :| []) -> True
            _ -> False)
    let fixed = Jet (millimetres <$> Vector3 200 150 50)
            (millimetres <$> Vector3 0 0 0) (millimetres <$> Vector3 0 0 0)
        angles = fmap (fmap radians) (Jet (Vector3 0 0 0) (Vector3 0 (pi/2) 0) (Vector3 0 0 0))
        joints = K.compensate K.JointComposition (millimetres 100) fixed angles
        x (Vector3 a _ _) = a; y (Vector3 _ b _) = b; z (Vector3 _ _ c) = c
        slides key component = J.Linear key
            (J.Limits (millimetresPerSecond 100) (millimetresPerSecondSquared (if key == "Z" then 100 else 200)))
            (component . K.slides <$> joints)
        rotation key component = J.Rotary key
            (J.Limits (radiansPerSecond 1) (radiansPerSecondSquared 0.5))
            (component . K.rotary <$> joints)
        allJoints = slides "X" x :| [slides "Y" y,slides "Z" z,rotation "A" x,rotation "B" y,rotation "C" z]
    feasible <- either (fail . show) pure (J.atRate (T.perSecond 0.5) allJoints)
    check "rotary B bounds the fixed-tip head's progress acceleration"
        (case J.rangeBounds feasible of
            Just (lower,upper) -> J.boundJoint lower == "B" && J.boundJoint upper == "B"
                && abs (T.inPerSecondSquared (J.boundValue lower)+1/pi) < 1e-12
                && abs (T.inPerSecondSquared (J.boundValue upper)-1/pi) < 1e-12
            _ -> False)
    check "the previously tested 0.2/s^2 time acceleration is locally feasible"
        (J.allows (T.perSecondSquared 0.2) feasible)
    check "faster progress accumulates X speed, Z curvature and B speed failures"
        (case J.atRate (T.perSecond 0.7) allJoints of
            Left problems -> case NE.toList problems of
                [J.LinearSpeedExceeded "X" _ _,J.LinearCurvatureExceeded "Z" _ _,J.RotarySpeedExceeded "B" _ _] -> True
                _ -> False
            _ -> False)
    (control,_,errors) <- probe []
    check ("joint units positive control: " ++ errors) (control == ExitSuccess)
    forM_ ["LINEAR_ANGULAR_LIMITS","ROTARY_LINEAR_DERIVATIVES"] $ \mode -> do
        (status,_,diagnostic) <- probe ["-D" ++ mode]
        check ("GHC rejects " ++ mode ++ ": " ++ diagnostic)
            (status /= ExitSuccess && "Couldn't match" `isInfixOf` diagnostic)
    adRetiming
    putStrLn "joint limits: 1200 substitution checks, interval conflict and 200 AD/time-law comparisons passed"
  where
    probe flags = readProcessWithExitCode "cabal"
        (["exec","--offline","--","ghc","-v0","-fno-code","-XGHC2024","-isrc/core","-ireference","-package","ad"]
            ++ flags ++ ["test/compile-fail/JointLimitsProbe.hs"]) ""

-- Independently differentiate the time-composed geometry. The numerical time
-- coordinate below is elapsed time divided by one second; its derivatives are
-- compared with bounds expressed in mm/s, mm/s^2, rad/s and rad/s^2.
adRetiming :: IO ()
adRetiming = forM_ [D.Tower,D.NestedForward] $ \method ->
    forM_ [0,0.25,0.5,0.75,1] $ \s -> do
        let slides = fmap (fmap millimetres) (D.differentiate method (fmap inMillimetres . slidePath) s)
            rotary = fmap (fmap radians) (D.differentiate method anglePath s)
            slide key component acceleration = J.Linear key
                (J.Limits (millimetresPerSecond 100) (millimetresPerSecondSquared acceleration))
                (component <$> slides)
            turn key component = J.Rotary key
                (J.Limits (radiansPerSecond 1) (radiansPerSecondSquared 0.5)) (component <$> rotary)
            joints = slide "X" x 200 :| [slide "Y" y 200,slide "Z" z 100,
                turn "A" x,turn "B" y,turn "C" z]
        forM_ [0,0.5,0.7,-0.5] $ \rate ->
            forM_ [-0.4,-0.2,0,0.2,0.4] $ \acceleration -> do
                let timeLaw :: Floating a => a -> a
                    timeLaw t = realToFrac s + realToFrac rate*t + realToFrac acceleration*t*t/2
                    slideMotion = D.differentiate method (fmap inMillimetres . slidePath . timeLaw) 0
                    rotaryMotion = D.differentiate method (anglePath . timeLaw) 0
                    direct = all ((<=100) . abs) (first slideMotion)
                        && abs (x (second slideMotion)) <= 200
                        && abs (y (second slideMotion)) <= 200
                        && abs (z (second slideMotion)) <= 100
                        && all ((<=1) . abs) (first rotaryMotion)
                        && all ((<=0.5) . abs) (second rotaryMotion)
                    admitted = either (const False) (J.allows (T.perSecondSquared acceleration))
                        (J.atRate (T.perSecond rate) joints)
                check ("AD/time-law admission " ++ show (method,s,rate,acceleration)) (admitted == direct)
  where
    x (Vector3 a _ _) = a
    y (Vector3 _ b _) = b
    z (Vector3 _ _ c) = c
    anglePath :: Floating a => a -> Vector3 a
    anglePath s = Vector3 0 (pi*s/2) 0
    slidePath :: Floating a => a -> Vector3 (Quantity Length a)
    slidePath s = H.compensate (millimetres 100) (millimetres <$> Vector3 200 150 50)
        (radians <$> anglePath s)
