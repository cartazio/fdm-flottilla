-- Author: Carter Schonwald
module ClockLaws (run) where

import Fleetholm.Clock qualified as C
import Fleetholm.Mechanics
import Control.Monad (foldM, forM_, unless)
import Data.List (isInfixOf, isPrefixOf)
import Data.Ratio ((%))
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Text.Read (readMaybe)

data MainDevice
data SecondDevice

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)

right :: Show e => Either e a -> IO a
right = either (fail . show) pure

type Pair = (Integer,Integer)
type PrintInput = (Pair,Pair,Pair,Integer,Integer,Double)
data Reference = Wrap (Integer,Integer,Integer,Integer)
    | Host ((Pair,Pair,Pair),Pair,Integer,Integer,Double)
    | Primary PrintInput | Secondary PrintInput deriving Read
type Stats = (Int,Int,Integer,Rational,Maybe (Int,Integer,Integer))

fraction :: Pair -> Rational
fraction (n,d) = n%d

reference :: Stats -> (Int,Reference) -> IO Stats
reference stats (index,record) = case record of
    Wrap (anchor,low,forward,nearest) -> do
        check "wire fixture within Word32 range" (low >= 0 && low < 4294967296)
        let point = C.tick anchor :: C.Tick MainDevice
            wire = C.wireTick (fromInteger low)
        check "ordered lift matches actual _handle_clock" (C.tickCount (C.forwardRepresentative point wire) == forward)
        check "nearest lift matches actual clock32_to_clock64" (C.tickCount (C.nearestRepresentative point wire) == nearest)
        pure stats
    Host ((sample,anchor,frequency),event,expected,request,inverse) -> do
        rate <- right (C.rate (fraction frequency))
        let mapping = C.clock (C.hostTime (seconds (fraction sample))) (C.tickPosition (fraction anchor)) rate
        compareClock mapping (C.hostTime (seconds (fraction event))) expected request inverse
    Primary input -> printCase input
    Secondary input -> printCase input
  where
    printCase (offset,frequency,event,expected,request,inverse) = do
        rate <- right (C.rate (fraction frequency))
        let mapping = C.clock (C.printTime (seconds (fraction offset))) (C.tickPosition 0) rate
        compareClock mapping (C.printTime (seconds (fraction event))) expected request inverse
    compareClock :: C.Clock domain MainDevice -> C.Instant domain -> Integer -> Integer -> Double -> IO Stats
    compareClock mapping event expected request inverse = do
        let actual = C.tickCount (C.truncateTick (C.toTicks mapping event))
            ticks = abs (actual-expected)
            inverseTime = inSeconds (C.timeCoordinate (C.fromTicks mapping (C.tickPosition (fromInteger request))))
            errorSeconds = abs (inverseTime-toRational inverse)
            errorTicks = errorSeconds*C.ticksPerSecond (C.clockRate mapping)
            (count,changed,worst,worstTime,witness) = stats
        check ("upstream integer conversion differs by at most one tick: " ++ show (index,actual,expected)) (ticks <= 1)
        check ("inverse correspondence differs by less than half a tick: " ++ show (index,errorTicks)) (errorTicks < 1%2)
        pure (count+1,changed+if ticks == 0 then 0 else 1,max worst ticks,max worstTime errorSeconds,
            if ticks > worst then Just (index,actual,expected) else witness)

run :: IO ()
run = do
    primaryRate <- right (C.rate 12000000 :: Either C.Problem (C.Rate MainDevice))
    secondaryRate <- right (C.rate 16000160 :: Either C.Problem (C.Rate SecondDevice))
    let primary = C.clock (C.hostTime (seconds 100)) (C.tickPosition 1200000000) primaryRate
        secondary = C.clock (C.hostTime (seconds 100)) (C.tickPosition 1600000000) secondaryRate
        printing = C.clock (C.printTime (seconds 0)) (C.tickPosition 1200000000) primaryRate
        aligned = C.align primary printing secondary
    forM_ [0,1%1000,1,60] $ \dt -> do
        let host = C.hostTime (seconds (100+dt))
            print' = C.printTime (seconds dt)
            tick = C.toTicks primary host
        check "exact host/tick affine inverse" (C.fromTicks primary tick == host)
        check "secondary alignment factors through common host time"
            (C.toTicks aligned print' == C.toTicks secondary host)
        check "cross-device conversion respects both clock maps"
            (C.transfer primary secondary tick == C.toTicks secondary host)
        check "changing the clock anchor preserves its correspondence"
            (C.toTicks (C.reanchor primary (C.hostTime (seconds 120))) host == tick)
    forM_ [-1%2,0,1%3,12+2%3] $ \x -> do
        let position = C.tickPosition x :: C.TickPosition MainDevice
            low = C.tickCount (C.floorTick position)
            high = C.tickCount (C.ceilingTick position)
        check "quantization directions and one-tick brackets"
            (fromInteger low <= x && x <= fromInteger high && high-low <= 1)
    let modulus = 4294967296
        anchor = C.tick (modulus-5) :: C.Tick MainDevice
        wire = C.wireTick 7
    check "ordered reply crosses ordinary 32-bit rollover" (C.tickCount (C.forwardRepresentative anchor wire) == modulus+7)
    check "nearest timestamp can precede the reference" (C.tickCount (C.nearestRepresentative (C.tick (modulus+7) :: C.Tick MainDevice) (C.wireTick 2)) == modulus+2)
    let distant = C.wireTick 2147483648 :: C.WireTick MainDevice
    check "nearest half-range tie chooses the earlier representative"
        (C.tickCount (C.nearestRepresentative (C.tick modulus) distant) == modulus-2147483648)
    unique <- right (C.tickRange (C.tick (modulus-10)) (C.tick (modulus+10)))
    check "bounded resolver proves a unique representative" (C.resolve unique wire == C.Unique (C.tick (modulus+7)))
    absent <- right (C.tickRange (C.tick (modulus+8)) (C.tick (modulus+12)))
    check "bounded resolver reports no candidate" (C.resolve absent wire == C.NoCandidate)
    broad <- right (C.tickRange (C.tick 0) (C.tick (2*modulus)))
    check "bounded resolver preserves rollover ambiguity"
        (C.resolve broad (C.wireTick 0 :: C.WireTick MainDevice) == C.Ambiguous (C.tick 0) (C.tick (2*modulus)))
    let cases = [(epoch*modulus+offset,width,low) | epoch <- [0..2], offset <- [-10,0,10],
                    width <- [0,1,20,modulus-1,modulus,modulus+10,2*modulus], low <- [0,1,7,modulus-1]]
    forM_ cases $ \(lo,width,low) -> do
        range <- right (C.tickRange (C.tick lo) (C.tick (lo+width)))
        let candidates = [C.tick (low+k*modulus) | k <- [-1..5], low+k*modulus >= lo, low+k*modulus <= lo+width]
            expected = case candidates of
                [] -> C.NoCandidate
                [candidate] -> C.Unique candidate
                first:rest -> C.Ambiguous first (last rest)
        check "bounded lift agrees with independently enumerated epochs"
            (C.resolve range (C.wireTick (fromInteger low) :: C.WireTick MainDevice) == expected)
    check "bounded lift corpus complete" (length cases == 252)
    check "rate validation preserves invertibility" (C.rate 0 == (Left C.NonPositiveRate :: Either C.Problem (C.Rate MainDevice)))
    forM_ [("ClockDeviceCoercion","Primary","Secondary"),("ClockDomainCoercion","C.Host","C.Print")] $ \(name,first,second) -> do
        (exit,_,errors) <- readProcessWithExitCode "ghc"
            ["-v0","-fno-code","-XGHC2024","-isrc/core","-isrc/frontend","-isrc/motion","-isrc/backend","-isrc/runtime","-ireference","test/compile-fail/" ++ name ++ ".hs"] ""
        check ("nominal clock roles reject " ++ name)
            (exit /= ExitSuccess && "Couldn't match type" `isInfixOf` errors && first `isInfixOf` errors && second `isInfixOf` errors)
    content <- readFile "research/generated/clock_reference_v1_20261105T012534NYC_5f589fd6c9b7.txt"
    records <- traverse (maybe (fail "cannot parse clock fixture") pure . readMaybe)
        (filter (\line -> not (null line) && not (isPrefixOf "#" line)) (lines content))
    check "clock source fixture complete" (length records == 340)
    (count,changed,worst,worstTime,witness) <- foldM reference (0,0,0,0,Nothing) (zip [0..] records)
    check "all affine source cases observed" (count == 300)
    putStrLn "clock: exact affine inverses, multi-device alignment, explicit rounding and bounded rollover resolution passed"
    putStrLn "clock: 252 bounded ranges match epoch enumeration; GHC rejects cross-domain and cross-device coercion"
    putStrLn ("clock: 40 actual host rollover cases agree exactly; 300 affine cases compared; different integer ticks="
        ++ show changed ++ "; maximum tick difference=" ++ show worst ++ "; witness=" ++ show witness)
    putStrLn ("clock: maximum inverse-time discrepancy/seconds=" ++ show (fromRational worstTime :: Double) ++ "; exact=" ++ show worstTime)
