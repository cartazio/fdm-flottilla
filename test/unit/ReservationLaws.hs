-- Author: Carter Schonwald
module ReservationLaws (run) where

import Control.Monad (foldM, forM_, unless)
import Fleetholm.Clock qualified as C
import Fleetholm.Runtime.Reservation qualified as R

data Device
data Resource
type Pool = R.State Resource Device
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    initial <- right (R.start 1 (C.tick 0)) :: IO Pool
    (ticket,reserved) <- right (R.reserve (C.tick 2) initial)
    (earlyRetired,late) <- right (R.advance (C.tick 100) reserved)
    check "elapsed time cannot retire an allocation still in transit"
        (null earlyRetired && R.available late == 0 && R.nextRelease late == Nothing)
    check "delayed delivery retains capacity even after its declared release bound"
        (R.reserve (C.tick 101) late == Left R.Full)
    (retired,free) <- right (R.processed ticket late)
    check "processing confirmation completes a past-due reservation"
        (retired == [ticket] && R.available free == 1)
    (beforeTime,confirmed) <- right (R.processed ticket reserved)
    check "processing alone cannot release a future reservation"
        (null beforeTime && R.available confirmed == 0 && R.nextRelease confirmed == Just (C.tick 2))
    (atTime,settled) <- right (R.advance (C.tick 2) confirmed)
    check "either evidence order gives the same retired reservation"
        (atTime == [ticket] && R.available settled == 1 && null (R.reservations settled))
    (fresh,reused) <- right (R.reserve (C.tick 101) free)
    check "a reused slot has a new identity; stale evidence cannot retire it"
        (fresh /= ticket && R.processed ticket reused == Left (R.Unknown ticket))
    check "retired confirmation cannot mint capacity"
        (R.processed ticket free == Left (R.Unknown ticket))
    check "lower clock evidence must remain monotone"
        (R.advance (C.tick 1) settled == Left (R.ClockRegressed (C.tick 2) (C.tick 1)))
    let cases = [(capacity,lag,delivery,receipt,bounds)
            | capacity <- [1..3], lag <- [0..2], delivery <- [1,2,4], receipt <- [0,1,3]
            , bounds <- [[2,4,6],[6,2,4],[1,1,1]]]
    forM_ cases $ \(capacity,lag,delivery,receipt,bounds) -> simulate capacity lag delivery receipt bounds
    putStrLn ("reservations: " ++ show (length cases)
        ++ " independent arrival/release traces; delayed processing, clock evidence and capacity conservation passed")

-- Independent device event trace. The host reserves before delivery, receives
-- confirmation later, and observes a possibly lagging device clock. Device
-- occupancy is counted from arrivals/releases, never from the host ledger.
data Sent = Sent { key :: Int, ticket :: R.Ticket Resource, arrives :: Integer, confirms :: Integer, releases :: Integer }

simulate :: Int -> Integer -> Integer -> Integer -> [Integer] -> IO ()
simulate capacity lag delivery receipt bounds = do
    initial <- right (R.start capacity (C.tick (-lag))) :: IO Pool
    (remaining,sent,final,retired) <- foldM step (zip [0..] bounds,[],initial,[]) [0..30]
    check "every admitted job eventually retires exactly once"
        (null remaining && length sent == length bounds && length retired == length bounds
            && all (\s -> length (filter (==ticket s) retired) == 1) sent
            && R.available final == capacity && null (R.reservations final))
  where
    step (pending,sent,state,oldRetired) now = do
        -- At an arrival, allocation needs a slot even if released immediately.
        forM_ [s | s <- sent, arrives s == now] $ \s -> do
            let occupied = length [p | p <- sent, arrives p <= now, releases p > now
                    , arrives p < now || key p < key s]
            check "device allocation never exceeds the trace's capacity" (occupied + 1 <= capacity)
        (clockRetired,observed) <- right (R.advance (C.tick (now-lag)) state)
        (confirmed,newRetired) <- foldM (\(pool,keys) s -> do
            (released,next) <- right (R.processed (ticket s) pool)
            pure (next,keys ++ released)) (observed,clockRetired) [s | s <- sent, confirms s == now]
        check "available capacity and live reservations partition the pool"
            (R.available confirmed + length (R.reservations confirmed) == capacity)
        case pending of
            [] -> pure ([],sent,confirmed,oldRetired ++ newRetired)
            (k,bound):rest -> case R.reserve (C.tick bound) confirmed of
                Left R.Full -> pure (pending,sent,confirmed,oldRetired ++ newRetired)
                Left problem -> fail (show problem)
                Right (identity,next) -> pure (rest,sent ++ [Sent k identity (now+delivery) (now+delivery+receipt)
                    (max (now+delivery) bound)],next,oldRetired ++ newRetired)
