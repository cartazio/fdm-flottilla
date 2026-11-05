-- Author: Carter Schonwald
module DeliveryLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Motion.Compression qualified as K
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (forM_, unless)
import Data.Either (isLeft)
import Data.List (isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.ByteString qualified as B
import Text.Read (readMaybe)

data Device
data Motor
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

type Spec = (Integer,Integer,Maybe Integer)

run :: IO ()
run = do
    windows
    examples
    -- All length-three words over these independent window/occupancy cases,
    -- against exhaustive arrival-time enumeration and an occupancy counter.
    let alphabet = [(0,3,Nothing),(0,1,Just 2),(0,3,Just 4),(1,2,Just 1),(2,3,Just 3),(3,4,Just 0)]
        batches = sequence (replicate 3 alphabet)
        pools = [[0],[0,0],[0,2],[1,3]]
    forM_ pools $ \initial -> forM_ batches (exhaustive initial)
    corpus <- readFile "research/generated/delivery_reference_v1_20261105T025925NYC_e815f6a56716.txt"
    fixtures <- traverse (maybe (fail "invalid native delivery fixture") pure . readMaybe)
        (filter (not . isPrefixOf "#") (lines corpus))
    improvements <- traverse native fixtures
    check "native corpus and nonallocating-command distinction present"
        (length fixtures == 27 && sum [length records | (_,_,_,records) <- fixtures] == 204 && sum improvements > 0)
    pipeline
    putStrLn "delivery: 864 exhaustive fixed-order admission cases; window intersection, counter horizon, capacity and earliest-arrival witnesses passed"
    putStrLn ("delivery: 27 native synchronization scenarios / 204 commands; earlier admissible arrivals=" ++ show (sum improvements))

makeJob :: (Int,Spec) -> IO (D.Job Device Int)
makeJob (identifier,(lo,hi,release)) = do
    w <- right (D.window (C.tick lo) (C.tick hi))
    pure (D.job w (maybe D.NoSlot (D.SlotUntil . C.tick) release) identifier)

makePool :: [Integer] -> IO (D.Pool Device)
makePool [] = fail "test pool must be nonempty"
makePool (x:xs) = pure (D.pool (C.tick x :| map C.tick xs))

exhaustive :: [Integer] -> [Spec] -> IO ()
exhaustive initial specs = do
    jobs <- traverse makeJob (zip [0..] specs)
    slots <- makePool initial
    let schedules = feasible initial specs
        actual = D.plan (D.start (C.tick 0) slots) jobs
    case (schedules,actual) of
        ([],Left _) -> pure ()
        ([],Right _) -> fail ("admitted infeasible schedule: " ++ show (initial,specs))
        (_:_,Left problem) -> fail ("rejected feasible schedule: " ++ show (initial,specs,problem))
        (_,Right (admissions,final)) -> do
            let arrivals = map (C.tickCount . D.arrivesAt) admissions
            check "earliest arrival vector dominates every feasible vector"
                (all (and . zipWith (<=) arrivals) schedules && arrivals `elem` schedules)
            check "declared command order and payload retained"
                (map (D.payload . D.admittedJob) admissions == [0..length specs-1])
            check "slot cardinality preserved" (sum (map snd (D.availability (D.remainingPool final))) == length initial)
            check "admission times monotone" (arrivals == sort arrivals)
            -- Batch splitting is the same state transducer; no hidden flush policy.
            forM_ [0..length jobs] $ \n -> do
                (first,middle) <- right (D.plan (D.start (C.tick 0) slots) (take n jobs))
                (second,end) <- right (D.plan middle (drop n jobs))
                check "batch split preserves result" (first ++ second == admissions && end == final)

-- Independent oracle: count unavailable initial slots and still-live earlier
-- jobs, never assign a slot or maintain a heap. Enumerate every integer arrival
-- in the requested windows, preserving command order. A zero-duration job must
-- still fit before it is released.
feasible :: [Integer] -> [Spec] -> [[Integer]]
feasible initial = go 0 []
  where
    capacity = length initial
    go _ _ [] = [[]]
    go previous live ((lo,hi,release):rest) =
        [ arrival:later
        | arrival <- [max previous lo..hi]
        , let busy = length (filter (>arrival) initial) + length (filter (>arrival) live)
        , maybe True (const (busy < capacity)) release
        , let next = maybe live (:live) release
        , later <- go arrival next rest ]

windows :: IO ()
windows = do
    forM_ [(a,b,c,d) | a <- [-2..2], b <- [a..3], c <- [-2..2], d <- [c..3]] $ \(a,b,c,d) -> do
        w <- right (D.window (C.tick a) (C.tick b) :: Either D.Problem (D.Window Device))
        v <- right (D.window (C.tick c) (C.tick d))
        case D.intersect w v of
            Left D.DisjointWindows -> check "empty intersection" (max a c > min b d)
            Left _ -> fail "unexpected intersection failure"
            Right overlap -> check "intersection denotes conjunction"
                (C.tickCount (D.earliest overlap) == max a c && C.tickCount (D.latest overlap) == min b d)
        check "intersection commutes" (D.intersect w v == D.intersect v w)
        check "intersection idempotent" (D.intersect w w == Right w)
    forM_ [0,-1,2147483648] $ \n -> check "ambiguous horizon rejected" (isLeft (D.horizon n :: Either D.Problem (D.Horizon Device)))
    h <- right (D.horizon (3*2^(29::Int)) :: Either D.Problem (D.Horizon Device))
    let target = C.tick (2^(32::Int)+12000000)
        w = D.beforeTarget h target
    forM_ [D.earliest w,D.latest w] $ \arrival ->
        check "wire target lifts uniquely across wrap throughout horizon"
            (C.nearestRepresentative arrival (C.lowWord target) == target)

examples :: IO ()
examples = do
    slots <- makePool [0]
    jobs <- traverse makeJob (zip [0..] [(0,10,Just 5),(0,10,Nothing),(0,10,Just 7)])
    (admissions,_) <- right (D.plan (D.start (C.tick 0) slots) jobs)
    check "nonallocating command can pass a busy pool" (map (C.tickCount . D.arrivesAt) admissions == [0,0,5])
    failed <- traverse makeJob (zip [0..] [(0,2,Just 10),(0,3,Just 11)])
    check "capacity conflict gives causal bounds" (case D.plan (D.start (C.tick 0) slots) failed of
        Left (1,D.Conflict required permitted previous free) -> map C.tickCount [required,permitted,previous] == [10,3,0]
            && fmap C.tickCount free == Just 10
        _ -> False)
    immediate <- traverse makeJob (zip [0..] [(2,2,Just 0),(2,2,Just 2),(2,2,Just 1)])
    (arrivals,_) <- right (D.plan (D.start (C.tick 0) slots) immediate)
    check "same-tick acquire/release retains command order" (map (C.tickCount . D.arrivesAt) arrivals == [2,2,2])

native :: (Int,Integer,[(Int,Int,Integer,Integer)],[(Int,Integer,Integer)]) -> IO Int
native (capacity,_,inputs,observations) = do
    jobs <- traverse (\(identifier,_,required) -> case [release | (_,i,_,release) <- inputs, i == identifier] of
        [release] -> makeJob (identifier,(0,required,if release == 0 then Nothing else Just release))
        _ -> fail "unknown native command identity") observations
    slots <- makePool (replicate capacity 0)
    (admissions,_) <- right (D.plan (D.start (C.tick 0) slots) jobs)
    let nativeArrivals = drop 1 (scanl max 0 [release | (_,release,_) <- observations])
        proposed = map (C.tickCount . D.arrivesAt) admissions
    check "explicit admission is no later than native fixed-order resource releases"
        (and (zipWith (<=) proposed nativeArrivals))
    check "native requested clocks agree with original inputs"
        (all (\(identifier,_,required) -> any (\(_,i,r,_) -> identifier == i && required == r) inputs) observations)
    forM_ [0..2] $ \lane -> do
        let original = [i | (l,i,_,_) <- inputs, l == lane]
            selected = [i | (i,_,_) <- observations, i `elem` original]
        check "native merge preserves each lane prefix" (selected `isPrefixOf` original)
    pure (length (filter id (zipWith (<) proposed nativeArrivals)))

pipeline :: IO ()
pipeline = do
    -- Three queued move runs on one stepper. Storage for each becomes reusable
    -- when that run is loaded, at the preceding run's endpoint. This explicit
    -- fixture assumes an initially idle device; it does not infer idle state.
    slots <- makePool [0]
    run' <- right (K.run 12000 4 0 :: Either (NonEmpty K.CommandProblem) (K.Run Device))
    jobs <- traverse (\anchor -> do
        bounds <- right (D.window (C.tick 0) (C.tick anchor))
        pure (D.job bounds (D.SlotUntil (C.tick anchor)) (S.QueueSteps run' :: S.Command Motor Device))) [0,48000,96000]
    (admissions,_) <- right (D.plan (D.start (C.tick 0) slots) jobs)
    check "queued move storage is reusable before its last pulse"
        (map (C.tickCount . D.arrivesAt) admissions == [0,0,48000])
    dictionary <- right (S.tags (S.tag 1) (S.tag 2) (S.tag 3))
    sequence' <- right (W.sequenceNumber 0)
    let object = S.objectId 7 :: S.ObjectId Motor Device
    forM_ admissions $ \admission -> do
        let command = D.payload (D.admittedJob admission)
        contents <- right (W.payload (S.encode W.NativeBits dictionary object command))
        (decodedFrame,frameRest) <- right (W.decodeFrame (W.encodeFrame (W.frame sequence' contents)))
        (decodedCommand,commandRest) <- right (S.decode dictionary object (W.payloadBytes (W.framePayload decodedFrame)))
        check "admitted typed command retains meaning across its frame"
            (decodedCommand == command && B.null frameRest && B.null commandRest)
