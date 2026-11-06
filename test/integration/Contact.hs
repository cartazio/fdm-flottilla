{-# LANGUAGE OverloadedStrings #-}
-- Successful sampling candidates remain distinct from stop reports and pin state.
-- Author: Carter Schonwald
module Contact (run) where

import Control.Monad (forM_,unless)
import Data.ByteString qualified as B
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.Query qualified as Q
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Host.Klipper.Contact qualified as Contact

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    dictionary <- B.readFile "test/fixtures/protocol/stepper-dictionary.json" >>= right . D.parse
    query <- right (Q.resolve (Q.Endstop (E.input 2)) dictionary)
    trigger <- right (T.resolve dictionary)
    samples <- right (E.sampling 10 3 100 False)
    let wire = B.concat . map (W.encodeWord32 W.NativeBits)
        report active why clock = right (T.decodeReport trigger (T.group 3) (wire [29,3,active,why,clock]))
        state next homing high = right (Q.decodeResponse query (wire [23,2,homing,next,high]))
        modulus = 4294967296
    forM_ [0,modulus-250,2*modulus] $ \epoch -> do
        let at n = C.tick (epoch+n)
        window <- right (C.tickRange (at 100) (at 1000))
        -- Cleanup cleared homing; the live pin may already have released.
        observed <- state (C.wireValue (C.lowWord (at 300))) 0 1
        forM_ [0,17,maxBound] $ \reportClock -> do
            hit <- report 0 1 reportClock
            contact <- right (Contact.locate window samples hit observed)
            check "candidate/confirmation survive epoch translation, cleanup and unrelated report clocks"
                (Contact.firstSampleTick contact == at 200 && Contact.confirmationTick contact == at 220)
        hit <- report 0 1 0
        single <- right (E.sampling 0 1 100 False)
        instantaneous <- right (Contact.locate window single hit observed)
        check "one sample has no invented confirmation delay"
            (Contact.firstSampleTick instantaneous == Contact.confirmationTick instantaneous)
        tiny <- right (C.tickRange (at 100) (at 119))
        check "a window shorter than confirmation is rejected before epoch resolution"
            (case Contact.locate tiny samples hit observed of
                Left (Contact.WindowTooShort _ 20) -> True
                _ -> False)
        short <- right (C.tickRange (at 100) (at 219))
        check "the complete confirming sample sequence must fit the observed window"
            (case Contact.locate short samples hit observed of Left _ -> True; Right _ -> False)
        wide <- right (C.tickRange (at 100) (at (modulus+1000)))
        check "two possible counter epochs remain ambiguous"
            (case Contact.locate wide samples hit observed of
                Left (Contact.CounterResolution _ _ (C.Ambiguous _ _)) -> True
                _ -> False)
        forM_ [(0,2),(0,3),(0,4),(1,1)] $ \(active,why) -> do
            other <- report active why 0
            check "stale nextwake cannot turn a host stop, timeout or active report into contact"
                (case Contact.locate window samples other observed of
                    Left (Contact.NotEndstopHit _ _) -> True
                    _ -> False)
    putStrLn "contact: retained candidate clock, oversampling span, epoch translation, ambiguous epochs and stop-reason evidence passed"
