{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module StepperSignal (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as S
import Fleetholm.Backend.Klipper.StepperSignal qualified as Signal
import Fleetholm.Mechanics

check :: String -> Bool -> IO ()
check name condition = unless condition (fail name)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    let firmware constants = right (D.parse (T.encodeUtf8 (T.replace "\"MCU\": \"synthetic\""
            ("\"MCU\":\"synthetic\"" <> constants) (T.decodeUtf8 bytes))))
        select dictionary = Signal.select dictionary S.RoundUpNominal
        ns n = seconds (n/1000000000)
    modern <- firmware ",\"STEPPER_STEP_BOTH_EDGE\":1"
    legacy <- firmware ",\"STEPPER_BOTH_EDGE\":1"
    absent <- firmware ""
    avr <- firmware ",\"STEPPER_STEP_BOTH_EDGE\":1,\"STEPPER_OPTIMIZED_UNSTEP\":40"
    -- Properties across a physically relevant duration range, both polarities,
    -- both driver contracts, and all firmware selection branches.
    forM_ [modern,legacy,absent,avr] $ \dictionary ->
        forM_ [Signal.ActiveHigh,Signal.ActiveLow] $ \polarity ->
            forM_ [Signal.SingleEdgeDriver,Signal.SwitchableDriver] $ \driver ->
                forM_ [0,1,99,100,149,150,151,499,500,501,2000,1000000] $ \n -> do
                    chosen <- right (select dictionary driver polarity (ns n))
                    let both = Signal.driverMode chosen == Signal.BothEdgeMode
                    check "MCU and required driver edge modes agree"
                        ((Signal.edge chosen == S.BothEdges) == both)
                    check "single-edge driver is never silently switched"
                        (driver /= Signal.SingleEdgeDriver || not both)
                    check "single-edge fallback preserves configured polarity"
                        (both || Signal.edge chosen == case polarity of Signal.ActiveHigh -> S.Rising; Signal.ActiveLow -> S.Falling)
                    check "request is retained even when wire width is a legacy sentinel"
                        (Signal.requestedDuration chosen == ns n)
                    case Signal.durationEncoding chosen of
                        Signal.LegacyBothEdgesSentinel -> check "legacy zero is tagged and only accompanies both edges"
                            (both && S.pulseTickCount (Signal.pulse chosen) == 0)
                        Signal.TimedPulse -> check "round-up never shortens the requested nominal duration"
                            (fromIntegral (S.pulseTickCount (Signal.pulse chosen)) / 12000000 >= inSeconds (ns n))
    forM_ [(modern,500,True),(modern,501,False),(legacy,150,True),(legacy,151,False)
          ,(absent,100,False),(avr,100,False)] $ \(dictionary,n,both) -> do
        chosen <- right (select dictionary Signal.SwitchableDriver Signal.ActiveLow (ns n))
        check "independently specified compatibility selection boundaries"
            ((Signal.driverMode chosen == Signal.BothEdgeMode) == both)
    old <- right (select legacy Signal.SwitchableDriver Signal.ActiveHigh (ns 100))
    check "legacy selection preserves 100ns request while emitting explicit zero sentinel"
        (Signal.durationEncoding old == Signal.LegacyBothEdgesSentinel && Signal.requestedDuration old == ns 100)
    up <- right (select modern Signal.SwitchableDriver Signal.ActiveHigh (ns 100))
    down <- right (Signal.select modern S.TruncateNominal Signal.SwitchableDriver Signal.ActiveHigh (ns 100))
    check "rounding policy is independent of edge selection"
        (Signal.edge up == Signal.edge down && S.pulseTickCount (Signal.pulse up) == 2 && S.pulseTickCount (Signal.pulse down) == 1)
    forM_ [modern,legacy] $ \dictionary -> check "negative duration cannot disappear into legacy encoding"
        (isLeft (select dictionary Signal.SwitchableDriver Signal.ActiveHigh (ns (-1))))
    forM_ ["false","1.5","-1","4294967296","\"1\""] $ \value -> do
        malformed <- firmware (",\"STEPPER_STEP_BOTH_EDGE\":" <> value)
        check "malformed capability is not silently treated as missing"
            (isLeft (select malformed Signal.SwitchableDriver Signal.ActiveHigh (ns 100)))
    putStrLn "step signal: paired MCU/driver modes, selection boundaries, nominal rounding and explicit legacy sentinel passed"
