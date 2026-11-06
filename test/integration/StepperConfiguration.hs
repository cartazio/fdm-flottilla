{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module StepperConfiguration (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as S
import Fleetholm.Mechanics

check :: String -> Bool -> IO ()
check label value = unless value (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    dictionary <- right (D.parse bytes)
    tag <- right (S.resolve dictionary)
    rate <- right (D.clockRate dictionary)
    step <- right (S.pin dictionary "PA3")
    direction <- right (S.pin dictionary "PA7")
    check "range pin names resolve to their wire identities" (S.pinNumber step == 3 && S.pinNumber direction == 7)
    forM_ ["PA16","PA03","PB3"] $ \name -> check "unknown or noncanonical range names rejected" (isLeft (S.pin dictionary name))
    width <- right (S.quantizePulse S.RoundUpNominal rate (seconds (2/1000000)))
    check "two microseconds at 12 MHz is 24 ticks" (S.pulseTickCount width == 24)
    down <- right (S.quantizePulse S.TruncateNominal rate (seconds (14/10000000)))
    up <- right (S.quantizePulse S.RoundUpNominal rate (seconds (14/10000000)))
    check "nominal pulse rounding alternatives remain explicit" (S.pulseTickCount down == 16 && S.pulseTickCount up == 17)
    check "negative pulse duration rejected" (isLeft (S.quantizePulse S.RoundUpNominal rate (seconds (-1/1000000))))
    let oid = Command.objectId 2
    forM_ [S.Rising,S.Falling,S.BothEdges] $ \mode -> do
        let setup = S.Setup oid step direction mode width
            encoded = S.encode tag setup
        check "stepper setup roundtrip preserves suffix" (S.decode tag oid (encoded <> "tail") == Right (setup,"tail"))
        forM_ [0..B.length encoded-1] $ \size ->
            check "truncated stepper setup rejected" (isLeft (S.decode tag oid (B.take size encoded)))
        check "setup matches independently specified firmware field encoding"
            (encoded == B.pack [6,2,3,7,case mode of S.Rising -> 0; S.Falling -> 1; S.BothEdges -> 127,24])
    check "unsupported edge discriminator rejected" (isLeft (S.decode tag oid (B.pack [6,2,3,7,2,24])))
    check "wrong object identity rejected" (isLeft (S.decode tag oid (B.pack [6,3,3,7,0,24])))
    let withPins table = D.parse (T.encodeUtf8 (T.replace "{ \"PA0\": [0, 16] }" table (T.decodeUtf8 bytes)))
    alias <- right (withPins "{\"PA0\":[0,16],\"LED\":3}")
    check "different firmware names may denote one physical pin" (S.pin alias "LED" == S.pin alias "PA3")
    overlap <- right (withPins "{\"PA0\":[0,16],\"PA3\":90}")
    check "overlapping definitions cannot silently pick a pin" (isLeft (S.pin overlap "PA3"))
    shifted <- right (withPins "{\"PC12\":[32,4],\"D\":[80,2]}")
    check "enumeration ranges honor numeric suffix origins"
        (D.enumerationValue "pin" "PC14" shifted == Right 34 && D.enumerationValue "pin" "D1" shifted == Right 81)
    forM_ ["{\"PA0\":[0,-1]}","{\"PA0\":[0,1.5]}","{\"PA0\":false}","{\"PA0\":-1}"] $ \table -> do
        malformed <- right (withPins table)
        check "invalid enumeration entries rejected on resolution" (isLeft (S.pin malformed "PA0"))
    -- Linux firmware uses GPIO(chip,line) = chip*288+line. Its pin arguments
    -- retain uint32 values even though config_stepper declares them as %c.
    linux <- right (withPins "{\"gpiochip1/gpio0\":[288,288]}")
    wide <- right (S.pin linux "gpiochip1/gpio3")
    check "firmware pin identity is not narrowed by the percent-c schema" (toInteger (S.pinNumber wide) == 291)
    let wideSetup = S.Setup oid wide direction S.Rising width
        wideBytes = B.pack [6,2,130,35,7,0,24]
    check "wide pin encoding preserves the firmware identity" (S.encode tag wideSetup == wideBytes)
    check "wide pin decoding preserves the firmware identity" (S.decode tag oid wideBytes == Right (wideSetup,B.empty))
    putStrLn "stepper configuration: pin ranges/aliases, explicit nominal pulse rounding and signed both-edge discriminator passed"
