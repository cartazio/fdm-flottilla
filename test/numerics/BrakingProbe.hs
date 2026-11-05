-- Printer-scale numerical experiment, not a selected planner implementation.
-- Author: Carter Schonwald
module BrakingProbe (run) where

import Fleetholm.Reference.Braking qualified as Exact
import Fleetholm.Reference.Lookahead qualified as Packed
import Fleetholm.Mechanics
import Control.Monad (foldM, unless)
import Data.Ratio ((%))

type Bound a = Quantity SquaredSpeed a
data Physical = Physical !(Quantity Speed Rational)
    !(Quantity Acceleration Rational) !(Quantity Length Rational)
data Workload = Workload String [Physical] !(Quantity Speed Rational)

-- An arithmetic expression evaluated at Rational and Double. No Semigroup or
-- Monoid instance: the exact law does not transfer to IEEE arithmetic.
data Transfer a = Identity | Transfer !(Bound a) !(Bound a)

combine :: (Num a, Ord a) => Transfer a -> Transfer a -> Transfer a
combine Identity y = y
combine x Identity = x
combine (Transfer c b) (Transfer d e) =
    let c' = min c (add b d)
    in Transfer c' (min c' (add b e))

apply :: (Num a, Ord a) => Transfer a -> Bound a -> Bound a
apply Identity x = x
apply (Transfer c b) x = min c (add x b)

summarize :: Ord a => (Bound a, Bound a) -> Transfer a
summarize (c,b) = Transfer c (min c b)

balanced :: (Num a, Ord a) => [Transfer a] -> Transfer a
balanced [] = Identity
balanced [x] = x
balanced xs = let (left,right) = splitAt (div (length xs) 2) xs
              in combine (balanced left) (balanced right)

chunks :: Int -> [a] -> [[a]]
chunks _ [] = []
chunks n xs = let (prefix,suffix) = splitAt n xs in prefix : chunks n suffix

data Grouping = LeftAssociated | Balanced | Chunked Int deriving Show

reduce :: (Num a, Ord a) => Grouping -> [Transfer a] -> Transfer a
reduce LeftAssociated = foldl' combine Identity
reduce Balanced = balanced
reduce (Chunked n) = foldl' combine Identity . map (foldl' combine Identity) . chunks n

physical :: Rational -> Rational -> Rational -> Physical
physical v a d = Physical (millimetresPerSecond v)
    (millimetresPerSecondSquared a) (millimetres d)

workloads :: [Workload]
workloads =
    [ Workload ("uniform/n=" ++ show n ++ "/v=" ++ show v ++ "/a=" ++ show a)
        (replicate n (physical v a (235 / fromIntegral n))) (millimetresPerSecond exit)
    | n <- [16,257,4096], v <- [5,25,300], a <- [100,3000], exit <- [0,5%2,5]]
    ++ [Workload "short-lines/4096x0.001mm" (replicate 4096 (physical 300 100 (1%1000)))
            (millimetresPerSecond exit) | exit <- [0,5]]
    ++ [Workload ("varying/n=" ++ show n) (varied n) (millimetresPerSecond exit)
        | n <- [64,513,4096], exit <- [0,5%2,5]]
    ++ [Workload "cap-equality/decimal" [physical (301%10) 3000 (3333%25000)]
            (millimetresPerSecond (103%10))]
    ++ [Workload "empty" [] (millimetresPerSecond 0)]
  where
    varied n =
        let weights = take n (cycle [1,7,30,110,333]) :: [Rational]
            total = sum weights
        in zipWith3 (\v a w -> physical v a (235 * w / total))
            (cycle [5,25,293%4,1201%8,300]) (cycle [100,500,3000]) weights

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

must :: String -> Maybe a -> IO a
must label = maybe (fail label) pure

prepare :: Physical -> IO (Exact.Segment, (Bound Rational, Bound Rational), (Bound Double, Bound Double))
prepare (Physical v a d) = do
    segment <- must "invalid exact workload segment" (Exact.segment v a d)
    v' <- must "speed conversion" (approximate v)
    a' <- must "acceleration conversion" (approximate a)
    d' <- must "length conversion" (approximate d)
    pure (segment, (squareSpeed v, brakingBudget a d), (squareSpeed v', brakingBudget a' d'))

-- Error arithmetic uses Rational on the EXACT binary floating encoding.
-- For 0 <= x,y <= 300^2:
-- |sqrt(x)-sqrt(y)| = |x-y|/(sqrt(x)+sqrt(y)) <= 300*|x-y|/(x+y).
-- Only display converts these rational measurements to Double.
data Witness = Witness
    { witnessName :: !String, expectedSquared :: !Rational, observedSquared :: !Rational
    , localAcceleration :: !Rational
    } deriving Show
data Maximum = Maximum !Rational !(Maybe Witness)
data Stats = Stats !Int !Int !Maximum !Maximum !Maximum

emptyStats :: Stats
emptyStats = Stats 0 0 (Maximum 0 Nothing) (Maximum 0 Nothing) (Maximum 0 Nothing)

type Results = [(String, Stats)]

update :: String -> (Stats -> IO Stats) -> Results -> IO Results
update tag action [] = do
    stats <- action emptyStats
    pure [(tag,stats)]
update tag action ((name,stats):rest)
    | tag == name = do
        next <- action stats
        pure ((name,next):rest)
    | otherwise = ((name,stats):) <$> update tag action rest

mergeStats :: Stats -> Stats -> Stats
mergeStats (Stats n k a b c) (Stats m j d e f) =
    Stats (n+m) (k+j) (larger a d) (larger b e) (larger c f)
  where
    larger x@(Maximum value _) y@(Maximum other _)
        | value >= other = x
        | otherwise = y

increase :: Rational -> Witness -> Maximum -> Maximum
increase value witness old@(Maximum previous _)
    | value > previous = Maximum value (Just witness)
    | otherwise = old

observe :: String -> Rational -> Rational -> Double -> Stats -> IO Stats
observe label acceleration expected observed (Stats count changed sqMax distanceMax speedMax) = do
    check (label ++ ": finite nonnegative squared-speed output")
        (not (isNaN observed || isInfinite observed) && observed >= 0 && observed <= 90000)
    check "reference speed envelope" (expected >= 0 && expected <= 90000 && acceleration > 0)
    let actual = toRational observed
        discrepancy = abs (actual - expected)
        distanceError = discrepancy / (2 * acceleration)
        speedBound = if actual + expected == 0 then 0 else 300 * discrepancy / (actual + expected)
        witness = Witness label expected actual acceleration
    pure $ Stats (count + 1) (changed + if discrepancy == 0 then 0 else 1)
        (increase discrepancy witness sqMax) (increase distanceError witness distanceMax)
        (increase speedBound witness speedMax)

runWorkload :: Results -> Workload -> IO Results
runWorkload initialStats (Workload name inputs exit) = do
    check "workload fits stated local scale" $
        sum [inMillimetres d | Physical _ _ d <- inputs] <= 235
            && all (\(Physical v a d) -> inMillimetresPerSecond v >= 0
                && inMillimetresPerSecond v <= 300
                && inMillimetresPerSecondSquared a >= 100
                && inMillimetresPerSecondSquared a <= 3000
                && inMillimetres d > 0) inputs
    prepared <- traverse prepare inputs
    terminal <- must "exit boundary" (Exact.boundary exit)
    exitFloat <- must "exit conversion" (approximate exit)
    let exactPairs = [p | (_,p,_) <- prepared]
        floatPairs = [p | (_,_,p) <- prepared]
        exactSegments = [s | (s,_,_) <- prepared]
        expected = map (inSquareMillimetresPerSquareSecond . Exact.boundarySquared)
            (scanr Exact.step terminal exactSegments)
        exactTransforms = map summarize exactPairs
        floatTransforms = map summarize floatPairs
        terminalSquared = squareSpeed exit
        terminalFloat = squareSpeed exitFloat
        unpack = inSquareMillimetresPerSquareSecond
        label = name ++ "/exit=" ++ show (inMillimetresPerSecond exit)
        accelerations = [inMillimetresPerSecondSquared a | Physical _ a _ <- inputs] ++ [100]
        -- Terminal comparison uses the minimum acceleration in this experiment;
        -- it makes no claim about a following physical segment.
        comparisons tag values = update tag $ \stats -> do
            check (tag ++ ": output length") (length values == length expected)
            foldM (\acc (i,a,want,got) -> observe (label ++ "/" ++ tag ++ "/boundary=" ++ show i)
                a want got acc) stats (zip4 [0 :: Int ..] accelerations expected values)
    packed <- either (fail . show) pure $
        Packed.packedBounds [(unpack c,unpack b) | (c,b) <- floatPairs] (unpack terminalFloat)
    stats1 <- comparisons "packed-sequential" packed initialStats
    let rightExact = map (\t -> unpack (apply t terminalSquared)) (scanr combine Identity exactTransforms)
        rightFloat = map (\t -> unpack (apply t terminalFloat)) (scanr combine Identity floatTransforms)
    check "exact normalized suffix expressions match the dimensioned recurrence" (rightExact == expected)
    stats2 <- comparisons "normalized-right" rightFloat stats1
    (entryExpected, entryAcceleration) <- case (expected, accelerations) of
        (e:_, a:_) -> pure (e,a)
        _ -> fail "internal probe error: missing terminal/reference acceleration"
    let reductions = [LeftAssociated, Balanced] ++ map Chunked [1,7,64,257]
    foldM (\stats grouping -> do
        check (show grouping ++ ": exact grouped expression preserves entry bound")
            (unpack (apply (reduce grouping exactTransforms) terminalSquared) == entryExpected)
        update ("normalized-" ++ show grouping)
            (observe (label ++ "/normalized-" ++ show grouping ++ "/boundary=0") entryAcceleration entryExpected
                (unpack (apply (reduce grouping floatTransforms) terminalFloat))) stats) stats2 reductions

zip4 :: [a] -> [b] -> [c] -> [d] -> [(a,b,c,d)]
zip4 (a:as) (b:bs) (c:cs) (d:ds) = (a,b,c,d) : zip4 as bs cs ds
zip4 _ _ _ _ = []

display :: String -> Maximum -> IO ()
display label (Maximum value witness) = do
    putStrLn (label ++ "=" ++ show (fromRational value :: Double))
    putStrLn (label ++ "/exact=" ++ show value)
    putStrLn (label ++ "/witness=" ++ show witness)

displayStats :: (String,Stats) -> IO ()
displayStats (tag,Stats count changed squared distance speed) = do
    putStrLn ("strategy=" ++ tag ++ "; observations=" ++ show count
        ++ "; nonzero-exact-discrepancies=" ++ show changed)
    display "maximum-squared-speed-error/mm^2-s^-2" squared
    display "maximum-equivalent-stopping-distance-error/mm" distance
    display "maximum-speed-error-upper-bound/mm-s^-1" speed

run :: IO ()
run = do
    -- Calibration: delta(v^2)=1 at a=100 means delta(d)=0.005 mm.
    calibrated <- observe "calibration" 100 100 101 emptyStats
    case calibrated of
        Stats 1 1 (Maximum sq _) (Maximum d _) (Maximum v _) ->
            check "exact error-metric calibration" (sq == 1 && d == 1%200 && v == 100%67)
        _ -> fail "calibration observation missing"
    results <- foldM runWorkload [] workloads
    let total@(Stats _ _ _ distance _) = foldl' mergeStats emptyStats (map snd results)
    putStrLn "braking numerical probe: exact Rational reference versus native Double expressions"
    putStrLn "scope: scalar backward braking bounds; no junction geometry, cruise ratio, clocks or device-step equivalence"
    putStrLn "envelope: speeds <=300 mm/s, acceleration 100..3000 mm/s^2, total length <=235 mm, up to 4096 segments"
    putStrLn ("workloads=" ++ show (length workloads))
    putStrLn "packed-sequential and normalized-right inspect every suffix boundary; other groupings inspect each workload entry only"
    displayStats ("all-observations",total)
    mapM_ displayStats results
    -- 40 mm rotation distance / (200 full steps * 16 microsteps) = 0.0125 mm.
    -- This is an XY scale comparison, not a quantization or hardware guarantee.
    let pitch = 1%80
        Maximum distanceValue _ = distance
    putStrLn ("distance-error/as-XY-microstep-fraction=" ++ show (fromRational (distanceValue / pitch) :: Double))
    check "sample discrepancy below reference XY microstep scale" (distanceValue < pitch)
