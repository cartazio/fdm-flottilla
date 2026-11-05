-- Author: Carter Schonwald
module PressureLaws (run) where

import Fleetholm.Mechanics
import Fleetholm.Motion.Pressure.Advance qualified as P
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

piece :: Rational -> Rational -> Rational -> Rational -> P.Participation -> IO P.Piece
piece d v a k = right . P.piece (seconds d) (millimetresPerSecond v)
    (millimetresPerSecondSquared a) (seconds k)

type RatioPair = (Integer,Integer)
type PieceInput = (RatioPair,RatioPair,RatioPair,RatioPair,Bool)
type Reference = (RatioPair,RatioPair,[PieceInput],[(RatioPair,Double)])

fraction :: RatioPair -> Rational
fraction (n,d) = n%d

reference :: (Int,Rational,Maybe (RatioPair,RatioPair,RatioPair)) -> Reference
    -> IO (Int,Rational,Maybe (RatioPair,RatioPair,RatioPair))
reference stats (origin,width,inputs,observations) = do
    pieces <- traverse (\(d,v,a,k,eligible) -> piece (fraction d) (fraction v) (fraction a) (fraction k)
        (if eligible then P.Eligible else P.Ineligible)) inputs
        >>= maybe (fail "empty pressure recipe") pure . NE.nonEmpty
    mode <- if fraction width == 0 then pure P.Disabled else P.Smoothed <$> right (P.window (seconds (fraction width)))
    let track = P.restExtended (millimetres (fraction origin)) pieces
        symbolic = P.compile P.Symbolic mode track
        interpolated = P.compile P.Interpolated mode track
        observe (count,worst,witness) (time,expected) = do
            let actual = inMillimetres (P.sample mode track (seconds (fraction time)))
                error' = abs (actual-toRational expected)
                tolerance = toRational (1e-11 * max 1 (abs expected))
            check ("pressure sample agrees with native host C: " ++ show (origin,width,time,actual,expected)) (error' <= tolerance)
            forM_ [symbolic,interpolated] $ \compiled ->
                check "compiled pressure polynomial agrees exactly with integral at native sample"
                    (P.compiledSample compiled (seconds (fraction time)) == millimetres actual)
            pure (count+1,max worst error',if error' > worst then Just (origin,width,time) else witness)
    check "pressure compiler coefficient methods agree for native scenario" (P.polynomials symbolic == P.polynomials interpolated)
    forM_ (P.polynomials symbolic) $ \polynomial -> forM_ [1/7,3/7,6/7] $ \u -> do
        let local = scale u (P.polynomialDuration polynomial)
            time = add (P.polynomialStart polynomial) local
        check "native-scenario intervals agree with the integral away from interpolation nodes"
            (P.evaluatePolynomial polynomial local == Just (P.sample mode track time))
    foldM observe stats observations

run :: IO ()
run = do
    window <- right (P.window (seconds (1%25)))
    check "smoothing declares symmetric future and past support" (P.halfWidth window == seconds (1%50))
    constant <- piece 1 0 0 (1%20) P.Eligible
    let still = P.restExtended (millimetres 7) (constant :| [])
    forM_ [-1,0,1%2,1,2] $ \t ->
        check "normalized convolution preserves constant position" (P.sample (P.Smoothed window) still (seconds t) == millimetres 7)
    linear <- piece 1 10 0 (1%20) P.Eligible
    let track = P.restExtended (millimetres 0) (linear :| [])
    check "interior constant velocity gets K*v displacement"
        (P.sample (P.Smoothed window) track (seconds (1%2)) == millimetres (11%2))
    check "disabled mode returns nominal motion without advance or smoothing"
        (P.sample P.Disabled track (seconds (1%2)) == millimetres 5)
    ineligible <- piece 1 10 0 (1%20) P.Ineligible
    let plain = P.restExtended (millimetres 0) (ineligible :| [])
    check "ineligible motion is still smoothed when the global filter is active"
        (P.sample (P.Smoothed window) plain (seconds 0) > millimetres 0)
    check "future support anticipates the onset of nominal motion"
        (P.sample (P.Smoothed window) track (seconds (-1%100)) > millimetres 0)
    accelerate <- piece 1 0 2 0 P.Ineligible
    let quadratic = P.restExtended (millimetres 0) (accelerate :| [])
    check "triangular averaging has the correct quadratic second moment"
        (P.sample (P.Smoothed window) quadratic (seconds (1%2)) == millimetres (1%4 + 1%15000))
    let translated = P.restExtended (millimetres 100) (linear :| [])
    forM_ [-1%100,0,1%100,1%2,1,101%100] $ \t ->
        check "pressure output is translation equivariant"
            (difference (P.sample (P.Smoothed window) translated (seconds t))
                (P.sample (P.Smoothed window) track (seconds t)) == millimetres 100)
    whole <- piece 1 0 2 (1%20) P.Eligible
    first <- piece (2%5) 0 2 (1%20) P.Eligible
    second <- piece (3%5) (4%5) 2 (1%20) P.Eligible
    let coarse = P.restExtended (millimetres 0) (whole :| [])
        refined = P.restExtended (millimetres 0) (first :| [second])
    forM_ [-1%100,0,39%100,2%5,41%100,1%2,1,101%100] $ \t ->
        check "splitting a polynomial piece does not change the convolution"
            (P.sample (P.Smoothed window) coarse (seconds t) == P.sample (P.Smoothed window) refined (seconds t))
    check "independent malformed piece fields accumulate" $
        case P.piece (seconds 0) (millimetresPerSecond 0) (millimetresPerSecondSquared 0) (seconds (-1)) P.Eligible of
            Left errors -> length errors == 2
            Right _ -> False
    content <- readFile "research/generated/pressure_reference_v1_20261105T004122NYC_d23e8c431f1c.txt"
    records <- traverse (maybe (fail "cannot parse pressure fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "pressure corpus complete" (length records == 70)
    (count,worst,witness) <- foldM reference (0,0,Nothing) records
    check "all native pressure samples compared" (count == 850)
    putStrLn "pressure: exact normalized convolution, K*v units, eligibility, future support and polynomial moments passed"
    putStrLn "pressure: both polynomial compilers agree exactly with the integral evaluator at every native reference sample"
    putStrLn ("pressure: 70 scenarios / " ++ show count ++ " native C samples agree; maximum absolute discrepancy/mm="
        ++ show (fromRational worst :: Double) ++ "; exact=" ++ show worst ++ "; witness=" ++ show witness)
