-- Author: Carter Schonwald
module ShaperLaws (run) where

import Fleetholm.Motion.InputShaper qualified as S
import Fleetholm.Motion.Machine qualified as M
import Fleetholm.Mechanics
import Fleetholm.Motion.Pressure.Advance qualified as P
import Fleetholm.Vector
import Control.Monad (foldM, forM_, unless)
import Data.List (isPrefixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Ratio ((%))
import Text.Read (readMaybe)

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

type Pair = (Integer,Integer)
type Triple a = (a,a,a)
type Piece = (Pair,Pair,Pair,Triple Pair)
type Reference = ([[(Pair,Pair)]],Triple Pair,[Piece],[(Double,Double)],[(Pair,[Double])])
type Stats = (Int,Rational,Maybe (Int,Pair,Int),Rational)

fraction :: Pair -> Rational
fraction (n,d) = n%d

vector :: Triple a -> Vector3 a
vector (x,y,z) = Vector3 x y z

axis :: Int -> Vector3 a -> a
axis 0 (Vector3 x _ _) = x
axis 1 (Vector3 _ y _) = y
axis _ (Vector3 _ _ z) = z

reference :: Stats -> (Int,Reference) -> IO Stats
reference (count,worst,witness,worstSupport) (index,(inputs,origin,pieces,expectedSupport,observations)) = do
    kernels <- traverse makeKernel inputs
    xyz <- case kernels of
        [x,y,z] -> pure (Vector3 x y z)
        _ -> fail "three axis kernels required"
    tracks <- traverse makeTrack [0,1,2]
    trajectory <- case tracks of
        [x,y,z] -> pure (\t -> Vector3 (P.nominal x t) (P.nominal y t) (P.nominal z t))
        _ -> fail "three nominal tracks required"
    let Vector3 sx sy sz = S.support <$> xyz
        unionSupport (S.Support p f) (S.Support q g) = S.Support (max p q) (max f g)
        xy = unionSupport sx sy
        required = [sx,sy,sz,xy,xy]
    check "native support observation count" (length expectedSupport == length required)
    supportErrors <- traverse (\(S.Support p f,(ep,ef)) -> do
        let errors = [abs (inSeconds p-toRational ep), abs (inSeconds f-toRational ef)]
        check "declared native generation windows equal trajectory support" (all (<= 1e-14) errors)
        pure (maximum errors)) (zip required expectedSupport)
    let observe (n,w,wi,ws) (time,expected) = do
            let position@(Vector3 x y z) = S.shapeVector xyz trajectory (seconds (fraction time))
                M.ActuatorPosition (Vector3 a b _) = M.toActuators M.CoreXY (M.ToolPosition position)
                values = [x,y,z,a,b]
            check "five native actuator observations required" (length expected == 5)
            foldM (\(nn,ww,wwi,wws) (slot,value,e) -> do
                let err = abs (inMillimetres value-toRational e)
                check ("native shaper disagreement: " ++ show (index,time,slot,value,e))
                    (err <= toRational (1e-11 * max 1 (abs e)))
                pure (nn+1,max ww err,if err > ww then Just (index,time,slot) else wwi,wws))
                (n,w,wi,ws) (zip3 [0..] values expected)
    foldM observe (count,worst,witness,maximum (worstSupport:supportErrors)) observations
  where
    makeKernel [] = pure mempty
    makeKernel (p:ps) = right (S.kernel (fmap (\(t,w) -> (seconds (fraction t),fraction w)) (p:|ps)))
    makeTrack i = do
        phases <- traverse (\(d,v,a,xyz) ->
            let direction = fraction (axis i (vector xyz))
            in right (P.piece (seconds (fraction d)) (millimetresPerSecond (direction*fraction v))
                (millimetresPerSecondSquared (direction*fraction a)) (seconds 0) P.Ineligible)) pieces
            >>= maybe (fail "nonempty nominal trajectory required") pure . NE.nonEmpty
        pure (P.restExtended (millimetres (fraction (axis i (vector origin)))) phases)

run :: IO ()
run = do
    a <- right (S.kernel ((seconds 0,1) :| [(seconds (1%50),1)]))
    b <- right (S.kernel ((seconds 0,1) :| [(seconds (1%100),2),(seconds (1%25),1)]))
    signed <- right (S.kernel ((seconds 0,2) :| [(seconds (1%100),-1)]))
    let kernels = [mempty,a,b,signed,a<>b]
        times = map seconds [-1%50,0,1%100,1%10]
        linear t = add (millimetres 7) (travelDistance (millimetresPerSecond 80) t)
        quadratic t = acceleratedDistance (millimetresPerSecond 30) (millimetresPerSecondSquared 500) t
        corner t = if t < seconds 0 then millimetres 0 else travelDistance (millimetresPerSecond 80) t
    forM_ kernels $ \k -> do
        check "kernel has unit mass" (sum (snd <$> S.impulses k) == 1)
        check "kernel has zero first moment" (sum [w * inSeconds t | (t,w) <- S.impulses k] == 0)
        check "kernel identity" (mempty<>k == k && k<>mempty == k)
        forM_ times $ \t -> do
            check "constant trajectory preserved" (S.shape k (const (millimetres 7)) t == millimetres 7)
            check "constant velocity trajectory preserved" (S.shape k linear t == linear t)
            let values = [quadratic (add t offset) | (offset,_) <- S.impulses k]
                shaped = S.shape k quadratic t
            check "convex kernels preserve the hull of their sampled positions"
                (not (S.isConvex k) || (shaped >= minimum values && shaped <= maximum values))
            check "support encloses every actual query" $
                all (\(offset,_) -> add t offset >= fst (S.requiredInterval k t)
                    && add t offset <= snd (S.requiredInterval k t)) (S.impulses k)
        forM_ kernels $ \j -> do
            check "exact convolution commutes" (k<>j == j<>k)
            let S.Support p fk = S.support k
                S.Support q fj = S.support j
                S.Support r fusedFuture = S.support (k<>j)
            check "composed support is bounded by summed requirements" (r <= add p q && fusedFuture <= add fk fj)
            check "convex kernels have additive support" (not (S.isConvex k && S.isConvex j)
                || (r == add p q && fusedFuture == add fk fj))
            forM_ times $ \t -> forM_ [linear,quadratic,corner] $ \f ->
                check "fused kernel equals sequential shaping" (S.shape (k<>j) f t == S.shape k (S.shape j f) t)
            forM_ kernels $ \h -> check "exact convolution associates" ((k<>j)<>h == k<>(j<>h))
    check "symmetric two-pulse support" (S.support a == S.Support (seconds (1%100)) (seconds (1%100)))
    check "signed coefficients are represented, not silently clipped" (not (S.isConvex signed) && S.isConvex a)
    check "zero total weight is rejected" (S.kernel ((seconds 0,1) :| [(seconds (1%100),-1)]) == Left S.ZeroTotalWeight)
    canonical <- right (S.kernel ((seconds 5,1) :| [(seconds (5+1%50),1),(seconds 9,0)]))
    check "delay origin and zero-weight pulses do not change the kernel" (canonical == a)
    duplicated <- right (S.kernel ((seconds 0,1) :| [(seconds 0,1),(seconds (1%50),2)]))
    check "coincident impulses combine" (duplicated == a)
    rescaled <- right (S.kernel ((seconds 0,-3) :| [(seconds (1%50),-3)]))
    check "nonzero amplitude rescaling leaves normalized semantics unchanged" (rescaled == a)
    futureOnly <- right (S.kernel ((seconds 0,-1) :| [(seconds (1%100),2)]))
    check "oppositely one-sided signed kernels need less than summed nonnegative support"
        (S.support signed == S.Support (seconds (1%50)) (seconds 0)
        && S.support futureOnly == S.Support (seconds 0) (seconds (1%50))
        && S.support (signed<>futureOnly) == S.Support (seconds (1%100)) (seconds (1%100)))
    let xy t = Vector3 (corner t) (scale 2 (quadratic t)) (millimetres 0)
        Vector3 x y _ = S.shapeVector (Vector3 a b mempty) xy (seconds 0)
        mixed t = let Vector3 px py _ = xy t in add px py
    check "different axis shapers cannot be moved after motor mixing"
        (add x y /= S.shape a mixed (seconds 0))
    putStrLn "shaper: exact convolution algebra, affine preservation, support and Cartesian-before-motor ordering passed"
    content <- readFile "research/generated/shaper_reference_v1_20261105T005420NYC_2ab2c40829b0.txt"
    records <- traverse (maybe (fail "cannot parse shaper fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "shaper corpus complete" (length records == 126)
    (count,worst,witness,worstSupport) <- foldM reference (0,0,Nothing,0) (zip [0..] records)
    check "all native actuator positions compared" (count == 11970)
    putStrLn ("shaper: 126 scenarios / " ++ show count ++ " actuator positions / 1260 support values match native host C")
    putStrLn ("shaper: maximum position discrepancy/mm=" ++ show (fromRational worst :: Double)
        ++ "; exact=" ++ show worst ++ "; witness=" ++ show witness)
    putStrLn ("shaper: maximum support discrepancy/seconds=" ++ show (fromRational worstSupport :: Double))
