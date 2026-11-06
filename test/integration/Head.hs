-- Shared-timeline fixed-tip witness. Author: Carter Schonwald
module Head (run) where

import Control.Monad (forM_, unless)
import Data.Foldable (toList)
import Data.ByteString qualified as B
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Word (Word8)
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Motion.JointPath qualified as J
import Fleetholm.Motion.Polynomial qualified as Timed
import Fleetholm.Motion.Pulse qualified as P
import Fleetholm.Motion.Steps qualified as S
import Fleetholm.Motion.TimeLaw qualified as Law
import Fleetholm.Reference.HeadFunction qualified as H
import Fleetholm.Vector (Vector3 (..))

data Device
data Motor
data Coordinates = Coordinates
    { slides :: Vector3 (Quantity Length Rational)
    , rotary :: Vector3 (Quantity PlaneAngle Rational) }
data Result = Result
    { pulses :: [(S.Direction,C.Tick Device)]
    , finalIndex :: Integer
    , endTime :: C.Instant C.Print }

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    -- B = 0.1u; X = 200 + 100(B-B^3/6); Z = 50 + 100(1-B^2/2+B^4/24).
    -- All six coordinates share the duration and every polynomial coefficient.
    shared <- right (Timed.phase (seconds 4)
        (coefficient (Vector3 200 150 150) (Vector3 0 0 0) :|
         [coefficient (Vector3 10 0 0) (Vector3 0 (1/10) 0),
          coefficient (Vector3 0 0 (-1/2)) (Vector3 0 0 0),
          coefficient (Vector3 (-1/60) 0 0) (Vector3 0 0 0),
          coefficient (Vector3 0 0 (1/2400)) (Vector3 0 0 0)]))
    let xs = (x . slides) <$> shared
        ys = (y . slides) <$> shared
        zs = (z . slides) <$> shared
        as = (x . rotary) <$> shared
        bs = (y . rotary) <$> shared
        cs = (z . rotary) <$> shared
    accelerationPhase <- right (Timed.phase (seconds 1) (0 :| [0,1/8]))
    cruisePhase <- right (Timed.phase (seconds 3) (1/8 :| [3/4]))
    decelerationPhase <- right (Timed.phase (seconds 1) (7/8 :| [1/4,-1/8]))
    timeLaw <- right (Law.restToRest (accelerationPhase :| [cruisePhase,decelerationPhase]))
    timeLawChecks
    -- Check polynomial substitution against independent nested evaluation,
    -- including both phase endpoints. This observes the geometric denotation.
    let evaluateScalar coeffs u = foldr1 (\c rest -> c+u*rest) coeffs
        evaluateCoordinate coeffs u = foldr1 (\c rest -> add c (scale u rest)) coeffs
    forM_ (zip (NE.toList (Law.phases timeLaw))
            (NE.toList (Law.apply timeLaw (Timed.coefficients xs)))) $ \(lawPhase,jointPhase) ->
        forM_ [0,1/7,1/2,6/7,1] $ \u ->
            check "polynomial time substitution agrees with nested path/time evaluation"
                (evaluateCoordinate (Timed.coefficients jointPhase) u
                    == evaluateCoordinate (Timed.coefficients xs) (evaluateScalar (Timed.coefficients lawPhase) u))
    precision <- right (S.precision (seconds (1/1000000000000)))
    rate <- right (C.rate 1000000)
    tolerance <- right (K.maxEarlyTicks 0)
    tags <- right (Command.tags (Command.tag 1) (Command.tag 2) (Command.tag 3))
    let origin = C.printTime (seconds 1)
        clock = C.clock (C.printTime (seconds 0)) (C.tickPosition 0) rate :: C.Clock C.Print Device
        linearBounds = J.Limits (millimetres 0) (millimetres 235)
            (millimetresPerSecond 3) (millimetresPerSecondSquared 3)
        rotaryBounds = J.Limits (radians (-1)) (radians 1)
            (radiansPerSecond (1/10)) (radiansPerSecondSquared (1/10))
        lower :: Word8 -> J.Units q v a -> J.Limits q v a -> J.Boundaries v -> Quantity q Rational
            -> S.PolynomialPhase q -> IO Result
        lower object units limits boundaries pitch phase = do
            admitted <- right (J.admit units limits boundaries (Law.apply timeLaw (Timed.coefficients phase)))
            spacing <- right (S.pitch pitch)
            let initial = NE.head (S.polynomialCoefficients phase)
                grid = S.grid spacing initial
                oid = Command.objectId object :: Command.ObjectId Motor Device
            (crossings,final) <- right (J.steps precision grid (S.stepIndex 0) origin admitted)
            requests <- traverse (right . P.quantize P.NearestTiesUp clock) crossings
            chunks <- right (K.compress K.LatestEnd tolerance (C.tick 0) requests)
            decodedPulses <- traverse (\chunk -> do
                let command = Command.QueueSteps (K.command chunk)
                    direction = Command.SetDirection (K.direction chunk)
                (decoded,rest) <- right (Command.decode tags oid (Command.encode Wire.NativeBits tags oid command))
                (decodedDirection,directionRest) <- right (Command.decode tags oid (Command.encode Wire.NativeBits tags oid direction))
                check "head firmware command round trip" (decoded == command && B.null rest)
                check "head firmware direction round trip" (decodedDirection == direction && B.null directionRest)
                case (decodedDirection,decoded) of
                    (Command.SetDirection d,Command.QueueSteps encoded) -> pure (map (d,) (NE.toList (K.expand (K.anchor chunk) encoded)))
                    _ -> fail "head queue decoded as another command") chunks
            check "head firmware runs retain all requested ticks and directions"
                (concat decodedPulses == map (\r -> (P.direction r,P.atTick r)) requests)
            check "every head pulse is within the shared time interval"
                (all (\event -> S.earliest event >= origin && S.latest event <= C.after (Law.duration timeLaw) origin) crossings)
            pure (Result (concat decodedPulses) (S.stepCount (S.index final)) (S.time final))
        linearBoundary a b = J.Boundaries (millimetresPerSecond a) (millimetresPerSecond b)
        rotaryBoundary a b = J.Boundaries (radiansPerSecond a) (radiansPerSecond b)
    linearResults <- Vector3
        <$> lower 0 J.Linear linearBounds (linearBoundary 0 0) (millimetres (1/200)) xs
        <*> lower 1 J.Linear linearBounds (linearBoundary 0 0) (millimetres (1/200)) ys
        <*> lower 2 J.Linear linearBounds (linearBoundary 0 0) (millimetres (1/200)) zs
    rotaryResults <- Vector3
        <$> lower 3 J.Rotary rotaryBounds (rotaryBoundary 0 0) (radians (1/10000)) as
        <*> lower 4 J.Rotary rotaryBounds (rotaryBoundary 0 0) (radians (1/10000)) bs
        <*> lower 5 J.Rotary rotaryBounds (rotaryBoundary 0 0) (radians (1/10000)) cs
    let results = toList linearResults ++ toList rotaryResults
    check "all six channels finish at the same time, including stationary channels"
        (Law.duration timeLaw == seconds 5 && all ((== C.after (Law.duration timeLaw) origin) . endTime) results)
    check "compensation emits the expected signed joint step counts"
        (map finalIndex results == [1997,0,-100,0,1000,0])
    check "stationary head coordinates emit no pulses"
        (map (length . pulses) results == [1997,0,100,0,1000,0])
    -- The analytic remainder bound is derived in motion-and-kinematics.md.
    -- These samples check the implementation against that bound; sampling is
    -- not the proof of the bound, nor a measurement of physical tracking.
    let approximationBound = 100*((1/10)^(5 :: Int)/120+(1/10)^(6 :: Int)/720) :: Rational
        evaluate phase u = foldr1 (\c rest -> add c (scale u rest)) (S.polynomialCoefficients phase)
    forM_ [0..100 :: Integer] $ \i -> do
        let u = fromInteger i/100
        slideSample <- maybe (fail "unrepresentable head slide sample") pure
            (traverse approximate (Vector3 (evaluate xs u) (evaluate ys u) (evaluate zs u)))
        angleSample <- maybe (fail "unrepresentable head angle sample") pure
            (traverse approximate (Vector3 (evaluate as u) (evaluate bs u) (evaluate cs u)))
        let tip = H.toolTip (millimetres 100) slideSample angleSample
            Vector3 tx ty tz = inMillimetres <$> tip
        check "compensated head stays inside the analytic tool-error bound at every checked sample"
            (abs (tx-200)+abs (ty-150)+abs (tz-50) <= fromRational approximationBound+1e-11)
    -- Conservative Euclidean command-space bound, in mm: sqrt(2) < 3/2
    -- for X/Z cell errors, plus L*angular-error and the approximation remainder.
    -- The 0.5 us tick rounding allowance uses the admitted rate bounds.
    let halfTick = 1/2000000
        commandBound = (3/2)*(1/400+3*halfTick)+100*(1/20000+(1/10)*halfTick)+approximationBound
        countAt tick result = sum [case direction of S.Forward -> 1; S.Backward -> -1 |
            (direction,at) <- pulses result, at <= tick]
    check "chosen synthetic grid and clock fit a 10 micrometre ideal command-space budget" (commandBound < 1/100)
    forM_ [0..257 :: Integer] $ \i -> do
        let tick = C.tick (1000000+5000000*i `div` 257)
            Vector3 nx _ nz = countAt tick <$> linearResults
            Vector3 _ nb _ = countAt tick <$> rotaryResults
            tip = H.toolTip (millimetres 100)
                (millimetres <$> Vector3 (200+fromInteger nx/200) 150 (150+fromInteger nz/200))
                (radians <$> Vector3 0 (fromInteger nb/10000) 0)
            Vector3 tx ty tz = inMillimetres <$> tip
        check "decoded pulse positions obey the model's command-space error budget at sampled clock ticks"
            ((tx-200)*(tx-200)+(ty-150)*(ty-150)+(tz-50)*(tz-50) <= (fromRational commandBound :: Double)^ (2 :: Int))
    putStrLn "head integration: six shared-timeline channels, admitted compensation, 3097 firmware pulses and fixed-tip approximation checks passed"
  where
    coefficient linear angular = Coordinates (millimetres <$> linear) (radians <$> angular)
    x (Vector3 a _ _) = a
    y (Vector3 _ b _) = b
    z (Vector3 _ _ c) = c

timeLawChecks :: IO ()
timeLawChecks = do
    let phase dt cs = right (Timed.phase (seconds dt) cs)
        rejected label predicate result = check label (case result of
            Left problems -> any predicate problems
            Right _ -> False)
    reversing <- phase 1 (0 :| [0,11,-18,8])
    rejected "endpoint-resting time law with interior reversal is rejected"
        (\problem -> case problem of Law.ReverseProgress 0 t -> t > seconds 0 && t < seconds 1; _ -> False)
        (Law.restToRest (reversing :| []))
    linear <- phase 1 (0 :| [1])
    check "rest-to-rest law requires rest at both endpoints"
        (case Law.restToRest (linear :| []) of
            Left problems -> NE.toList problems == [Law.NonzeroEntryRate,Law.NonzeroExitRate]
            _ -> False)
    accelerate <- phase 1 (0 :| [0,1/8])
    decelerate <- phase 1 (7/8 :| [1/4,-1/8])
    shifted <- phase 3 (1/8+1/100 :| [3/4])
    check "time-law progress discontinuities accumulate at both joins"
        (case Law.restToRest (accelerate :| [shifted,decelerate]) of
            Left problems -> NE.toList problems == [Law.ProgressJump 1,Law.ProgressJump 2]
            _ -> False)
    slowStart <- phase 2 (0 :| [0,1/8])
    cruise <- phase 3 (1/8 :| [3/4])
    rejected "time-law rate joins use physical durations"
        (== Law.RateJump 1) (Law.restToRest (slowStart :| [cruise,decelerate]))
    first <- phase 2 (0 :| [0,3/2,-1])
    hold <- phase 1 (1/2 :| [])
    second <- phase 2 (1/2 :| [0,3/2,-1])
    law <- right (Law.restToRest (first :| [hold,second]))
    check "monotone time laws may hold at interior rest" (Law.duration law == seconds 5)
    wrongRange <- phase 1 (2 :| [])
    check "time-law progress endpoints are checked"
        (case Law.restToRest (wrongRange :| []) of
            Left problems -> NE.toList problems == [Law.InitialProgress 2,Law.FinalProgress 2]
            _ -> False)
