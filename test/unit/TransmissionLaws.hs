-- Author: Carter Schonwald
module TransmissionLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.ClockBounds qualified as B
import Fleetholm.Runtime.Delivery qualified as D
import Fleetholm.Runtime.Dispatch qualified as S
import Fleetholm.Runtime.Transmission qualified as T
import Fleetholm.Mechanics
import Fleetholm.Backend.Klipper.Wire qualified as W
import Control.Monad (forM, forM_, unless)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))

data Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: Rational -> C.Instant C.Host
host = C.hostTime . seconds
time :: C.Instant C.Host -> Rational
time = inSeconds . C.timeCoordinate

clock :: Rational -> Rational -> IO (B.Envelope Device)
clock lo hi = do
    a <- right (C.rate lo)
    b <- right (C.rate hi)
    band <- right (B.rateBand a b)
    sample <- right (B.observation (host 0) (host 0) (C.tickPosition 0) (C.tickPosition 0))
    pure (B.begin band sample)

-- Window, occupancy, link service, post-service delay.
type Spec = (Integer,Integer,Maybe Integer,Rational,(Rational,Rational))

makeTransfer :: (Int,Spec) -> IO (T.Transfer Device Int)
makeTransfer (identifier,(lo,hi,release,service,(dl,dh))) = do
    bounds <- right (D.window (C.tick lo) (C.tick hi))
    duration <- right (T.service (seconds service))
    delay <- right (S.latency (seconds dl) (seconds dh))
    pure (T.transfer duration delay (D.job bounds (maybe D.NoSlot (D.SlotUntil . C.tick) release) identifier))

run :: IO ()
run = do
    model <- clock 1 2
    let alphabet = [(0,12,Nothing,1/4,(0,1/2)),(0,12,Just 3,1/4,(0,1/2))
                   ,(1,12,Just 5,1/2,(1/4,3/4)),(0,1,Just 0,1/4,(0,0))]
        batches = sequence (replicate 3 alphabet)
    results <- forM [(o,m,c,b) | o <- [T.SeparatedArrivals,T.FIFOChannel]
                              , m <- [S.ContinuousCoordinate,S.FloorCounter], c <- [1,2], b <- batches] $ \(o,m,c,b) ->
        scenario model o m c b
    check "case population exercises admission and rejection" (length results == 512 && or results && not (and results))
    alternatives
    inconsistent
    initialSlots
    putStrLn ("transmission: 512 ordered three-command cases; admitted=" ++ show (length (filter id results))
        ++ "; clock/delay realizations, buffer occupancy, link exclusion, target windows, batch composition and ordering alternatives passed")

scenario :: B.Envelope Device -> T.Ordering -> S.Meaning -> Int -> [Spec] -> IO Bool
scenario model ordering meaning capacity specs = do
    transfers <- traverse makeTransfer (zip [0..] specs)
    let initial = T.start ordering meaning model (host 0) (C.tick 0 :| replicate (capacity-1) (C.tick 0))
    case T.plan initial transfers of
        Left _ -> pure False -- This conservative planner does not claim completeness.
        Right (scheduled,final) -> do
            let sends = map (time . T.sentAt) scheduled
                services = [duration | (_,_,_,duration,_) <- specs]
                delayChoices = [[duration+dl,duration+(dl+dh)/2,duration+dh] | (_,_,_,duration,(dl,dh)) <- specs]
                traces = [arrivals | delays <- sequence delayChoices, let arrivals = zipWith (+) sends delays
                                    , arrivals == sort arrivals]
            check "FIFO assumptions admit at least one realization" (not (null traces))
            check "link service excludes overlap" (and (zipWith (<=) (zipWith (+) sends services) (drop 1 sends)))
            check "capacity preserved" (sum (map snd (T.slotAvailability final)) == capacity)
            check "payload order preserved" (map (D.payload . T.transferJob . T.scheduledTransfer) scheduled == [0,1,2])
            if ordering == T.SeparatedArrivals
                then check "separated variant orders every delay combination"
                    (all (\delays -> let arrivals = zipWith (+) sends delays in arrivals == sort arrivals) (sequence delayChoices))
                else pure ()
            forM_ traces $ \arrivals -> forM_ [1,3/2,2] $ \rate -> do
                forM_ (zip3 [0..] specs (zip arrivals scheduled)) $ \(index,(lo,hi,uses,_,_),(arrival,item)) -> do
                    let ticks = rate*arrival
                        inside = case meaning of
                            S.ContinuousCoordinate -> ticks >= fromInteger lo && ticks <= fromInteger hi
                            S.FloorCounter -> let count = floor ticks :: Integer in count >= lo && count <= hi
                        live = length [() | ((_,_,Just release,_,_),earlier) <- take index (zip specs arrivals)
                                          , max earlier (fromInteger release/rate) > arrival]
                    check "actual arrival satisfies device target" inside
                    check "independent occupancy counter fits transient allocation" (maybe True (const (live < capacity)) uses)
                    check "reported arrival enclosure contains each ordered realization"
                        (time (T.earliestArrival item) <= arrival && arrival <= time (T.latestArrival item))
            forM_ [0..3] $ \cut -> do
                (first,middle) <- right (T.plan initial (take cut transfers))
                (second,end) <- right (T.plan middle (drop cut transfers))
                check "batch split retains planning state" (first ++ second == scheduled && end == final)
            pure True

alternatives :: IO ()
alternatives = do
    model <- clock 12000000 12000000
    bitrate <- right (T.bitRate 250000)
    seqNumber <- right (W.sequenceNumber 0)
    bytes <- right (W.payload (BS.pack [1,2,3]))
    let duration = T.uart8N1Service bitrate (W.frame seqNumber bytes)
    check "UART service includes full eight-byte frame at ten bits per byte"
        (T.serviceDuration duration == seconds (8*10/250000))
    delay <- right (S.latency (seconds 0) (seconds (1/1000)))
    bounds <- right (D.window (C.tick 0) (C.tick 120000))
    let transfers = [T.transfer duration delay (D.job bounds D.NoSlot identifier) | identifier <- [0::Int,1]]
        initial ordering = T.start ordering S.ContinuousCoordinate model (host 0) (C.tick 0 :| [])
    (separated,_) <- right (T.plan (initial T.SeparatedArrivals) transfers)
    (fifo,_) <- right (T.plan (initial T.FIFOChannel) transfers)
    check "ordering contracts have a concrete throughput distinction"
        (map (time . T.sentAt) separated == [0,1/1000] && map (time . T.sentAt) fifo == [0,8*10/250000])
    check "host availability is honored"
        (case T.plan (T.availableAfter (host (1/100)) (initial T.FIFOChannel)) transfers of Left _ -> True; Right _ -> False)

inconsistent :: IO ()
inconsistent = do
    model <- clock 1 1
    transfers <- traverse makeTransfer (zip [0..] [(0,20,Nothing,0,(10,10)),(0,5,Nothing,0,(0,0))])
    let initial = T.start T.FIFOChannel S.ContinuousCoordinate model (host 0) (C.tick 0 :| [])
    check "incompatible FIFO latency assumptions are explicit"
        (case T.plan initial transfers of Left (1,T.DispatchConflict (S.EmptySendInterval lo hi _)) -> lo == host 10 && hi == host 5; _ -> False)
    feasible <- traverse makeTransfer (zip [0..] [(0,20,Nothing,0,(10,10)),(0,20,Nothing,0,(0,0))])
    (scheduled,_) <- right (T.plan initial feasible)
    check "later send resolves a FIFO timing conflict" (map (time . T.sentAt) scheduled == [0,10])

initialSlots :: IO ()
initialSlots = do
    check "negative service rejected" (T.service (seconds (-1)) == Left T.NegativeService)
    check "zero bitrate rejected" (T.bitRate 0 == Left T.NonPositiveBitRate)
    model <- clock 1 2
    transfers <- traverse makeTransfer (zip [0..] [(0,20,Just 5,0,(0,0)),(0,20,Just 6,0,(0,0))])
    let initial = T.start T.FIFOChannel S.ContinuousCoordinate model (host 0) (C.tick 0 :| [C.tick 2])
    (scheduled,_) <- right (T.plan initial transfers)
    check "initial occupied slot is lifted using latest feasible release"
        (map (time . T.sentAt) scheduled == [0,2])
    case scheduled of
        [_,second] -> forM_ [1,3/2,2] $ \rate ->
            check "initial-slot reservation covers all sampled clocks" (time (T.sentAt second) >= 2/rate)
        _ -> fail "expected two initial-slot admissions"
