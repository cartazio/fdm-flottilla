-- Author: Carter Schonwald
module WindowLaws (run) where

import Fleetholm.Mechanics
import Fleetholm.Motion.Window qualified as W
import Fleetholm.Motion.Trajectory qualified as T
import Control.Monad (foldM, unless)
import Data.Foldable (toList)
import Data.List (isPrefixOf)
import Text.Read (readMaybe)

type Record = (Int, Int, Bool, [[Double]], [[Double]], [Int])

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

close :: Double -> Double -> Bool
close x y = abs (x-y) <= 1e-11 * max 1 (max (abs x) (abs y))

item :: [Double] -> IO ([Double],W.Constraints)
item row@[_tag,_distance,_acceleration,entry,peak,budget,cruiseEntry,cruiseBudget] = do
    limits <- right (W.constraints (W.Spec (sq entry) (sq peak) (sq budget) (sq cruiseEntry) (sq cruiseBudget)))
    pure (row,limits)
  where sq = squareMillimetresPerSquareSecond
item _ = fail "malformed lookahead input row"

data PhaseStats = PhaseStats Int Int Rational (Maybe ([Double],[Double]))

phaseAgreement :: PhaseStats -> (W.Choice [Double], [Double]) -> IO PhaseStats
phaseAgreement (PhaseStats accepted rejected worst witness) (choice,reference) = case (W.payload choice, reference) of
    ([tag,d,a,_,_,_,_,_], [_,_,_,_,ta,tc,td]) -> do
        let exact = squareMillimetresPerSquareSecond . toRational . inSquareMillimetresPerSquareSecond
            attempt = T.request (millimetres (toRational d)) (exact (W.entrySquared choice))
                (exact (W.exitSquared choice)) (exact (W.peakSquared choice)) (millimetresPerSecondSquared (toRational a))
        case attempt of
            Right req -> do
                profile <- right (T.timePlan (T.plan req))
                check "accepted selected speeds lower to reference phase durations"
                    (and (zipWith close (map inSeconds (toList (T.phaseDurations profile))) [ta,tc,td]))
                pure (PhaseStats (accepted+1) rejected worst witness)
            Left faults -> do
                check ("unexpected trajectory contract failure at " ++ show (tag,d,a,faults))
                    (toList faults == [T.UnreachableEndpoints])
                let delta = abs (inSquareMillimetresPerSquareSecond (difference
                        (exact (W.entrySquared choice)) (exact (W.exitSquared choice))))
                    available = inSquareMillimetresPerSquareSecond $
                        brakingBudget (millimetresPerSecondSquared (toRational a)) (millimetres (toRational d))
                    excessDistance = (delta - available) / (2 * toRational a)
                check "strict rejection has a positive measured physical discrepancy" (excessDistance > 0)
                pure $ PhaseStats accepted (rejected+1) (max worst excessDistance)
                    (if excessDistance > worst then Just (W.payload choice,reference) else witness)
    _ -> fail "malformed choice or timing reference"

data Progress = Progress Int [([Double],W.Constraints)] Int Int Int Int PhaseStats

observe :: Progress -> Record -> IO Progress
observe (Progress previous previousHeld releases holds partials selectedCount phaseStats)
    (scenario,event,lazy,input,expected,retained) = do
    window <- traverse item input
    let prefix = if scenario == previous then previousHeld else []
    check "retained suffix survives until the next append/flush"
        (isPrefixOf prefix window)
    let actualWindow = prefix ++ drop (length prefix) window
    result <- right (W.select (if lazy then W.Lazy else W.Drain) actualWindow)
    let selected = W.released result
        remaining = W.retained result
        actualRows =
            [ [tag, inSquareMillimetresPerSquareSecond (W.entrySquared choice),
                    inSquareMillimetresPerSquareSecond (W.peakSquared choice),
                    inSquareMillimetresPerSquareSecond (W.exitSquared choice)]
            | choice <- selected, tag:_ <- [W.payload choice]]
        expectedRows = map (take 4) expected
    check ("release count/order/selected speeds at " ++ show (scenario,event))
        (length actualRows == length expectedRows
            && and (zipWith (\xs ys -> length xs == length ys && and (zipWith close xs ys)) actualRows expectedRows))
    check "retained suffix is unchanged and has the expected IDs"
        (remaining == drop (length selected) window
            && [round tag | (tag:_,_) <- remaining] == retained)
    check "drain leaves no retained input" (lazy || null remaining)
    nextPhaseStats <- foldM phaseAgreement phaseStats (zip selected expected)
    pure (Progress scenario remaining (releases + if null selected then 0 else 1)
        (holds + if lazy && null selected && not (null input) then 1 else 0)
        (partials + if not (null selected) && not (null remaining) then 1 else 0)
        (selectedCount + length selected) nextPhaseStats)

run :: IO ()
run = do
    content <- readFile "research/generated/lookahead_reference_v1_20261104T232913NYC_11bca9e2567a.txt"
    let lines' = filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content)
    records <- traverse (maybe (fail "cannot parse lookahead fixture") pure . readMaybe) lines'
    check "full fixture present" (length records == 2688)
    Progress _ _ releases holds partials selectedCount (PhaseStats accepted rejected worst witness) <-
        foldM observe (Progress (-1) [] 0 0 0 0 (PhaseStats 0 0 0 Nothing)) records
    check "reference exercises holds, partial releases, and drains" (holds > 0 && partials > 0 && releases > 0)
    let sq = squareMillimetresPerSquareSecond
    check "independent input failures accumulate" $
        case W.constraints (W.Spec (sq (-1)) (sq 0) (sq (-1)) (sq (0/0)) (sq (-1))) of
            Left faults -> length faults == 5
            Right _ -> False
    unanchored <- right (W.constraints (W.Spec (sq 100) (sq 100) (sq 1) (sq 100) (sq 1)))
    check "malformed window cannot emit a zero-speed nonempty trajectory"
        (W.select W.Drain [((),unanchored)] == Left W.NonPositiveSelectedPeak)
    putStrLn ("window: 120 scenarios / 2688 upstream events; released moves=" ++ show selectedCount
        ++ ", release events=" ++ show releases ++ ", holds=" ++ show holds ++ ", partial releases=" ++ show partials)
    check "composition experiment covers both agreement and strict numeric-contract rejection"
        (accepted > 0 && rejected > 0 && accepted + rejected == selectedCount)
    putStrLn ("window/trajectory: accepted exact lowerings=" ++ show accepted
        ++ "; strict reachability rejections=" ++ show rejected)
    putStrLn ("window/trajectory: maximum equivalent reachability discrepancy/mm=" ++ show (fromRational worst :: Double))
    putStrLn ("window/trajectory: exact discrepancy=" ++ show worst ++ "; witness=" ++ show witness)
    putStrLn "window/trajectory: strict exact and floating contracts remain distinct; no tolerance or repair has been selected"
