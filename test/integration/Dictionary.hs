{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Dictionary (run) where

import Codec.Compression.Zlib qualified as Zlib
import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.ByteString.Lazy qualified as L
import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.StepperCommand qualified as Command
import Fleetholm.Backend.Klipper.Wire qualified as Wire
import Fleetholm.Clock qualified as Clock
import Fleetholm.Host qualified as Host
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Mechanics
import Fleetholm.Motion.Path qualified as Path
import Fleetholm.Motion.Steps qualified as Steps
import Firmware qualified

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    dictionary <- right (Dictionary.parse bytes)
    let compressed = L.toStrict (Zlib.compress (L.fromStrict bytes))
    check "compressed identify dictionary agrees with file dictionary" (Dictionary.identify compressed == Right dictionary)
    forM_ [0 .. B.length compressed - 1] $ \size ->
        check "every truncated compressed dictionary returns an error" (isLeft (Dictionary.identify (B.take size compressed)))
    check "compressed dictionary checksum failure cannot publish parsed output"
        (isLeft (Dictionary.identify (B.init compressed <> B.singleton (B.last compressed + 1))))
    check "trailing compressed data is explicit" (isLeft (Dictionary.identify (compressed <> "trailing")))
    tags <- right (Dictionary.stepperTags dictionary)
    expected <- right (Command.tags (Command.tag (-32)) (Command.tag 42) (Command.tag 320))
    check "full command schemas resolve signed dictionary IDs" (tags == expected)
    rate <- right (Dictionary.clockRate dictionary)
    check "dictionary frequency is a typed device tick rate" (Clock.ticksPerSecond rate == 12000000)
    let change before after = T.encodeUtf8 (T.replace before after (T.decodeUtf8 bytes))
    wrongSchema <- right (Dictionary.parse (change "count=%hu" "count=%u"))
    check "matching command names with incompatible fields are rejected" (isLeft (Dictionary.stepperTags wrongSchema))
    check "duplicate message IDs across commands and responses are rejected"
        (isLeft (Dictionary.parse (change "data=%.*s\": 0" "data=%.*s\": 42")))
    forM_ ["1.5","2147483648","true"] $ \bad ->
        check "message IDs must be signed 32-bit integers" (isLeft (Dictionary.parse (change "\": -32" ("\": " <> bad))))
    forM_ ["0","-1","\"fast\"","null"] $ \bad -> do
        invalidClock <- right (Dictionary.parse (change "12000000" bad))
        check "invalid clock constant cannot construct a device rate" (isLeft (Dictionary.clockRate invalidClock :: Either Dictionary.Problem (Clock.Rate Sim.Device)))
    forM_ ["{","[]","{\"commands\":{}}"] $ \bad ->
        check "malformed or incomplete dictionary is rejected" (isLeft (Dictionary.parse bad))
    profile <- right Sim.cartesian
    let Host.Report _ planned = Host.gcode (Sim.planner profile) Path.EndpointKnots "dictionary.gcode" "G1 X1 F60\n"
    (plan,_) <- right planned
    let lower = (Sim.lowering profile) { Host.deviceClock = Clock.clock (Clock.printTime (seconds 0)) (Clock.tickPosition 0) rate }
    output <- right (Host.channel lower Path.MotorA (Sim.grid profile) (Steps.stepIndex 0) plan)
    original <- right (Host.channel (Sim.lowering profile) Path.MotorA (Sim.grid profile) (Steps.stepIndex 0) plan)
    -- Decode with independently specified IDs, not the resolver being tested.
    commands <- traverse (\case
        Host.Device command -> do
            (decoded,rest) <- right (Command.decode expected (Command.objectId 7)
                (Command.encode Wire.NativeBits tags (Command.objectId 7) command))
            check "resolved dictionary emits complete firmware commands" (B.null rest)
            pure decoded
        Host.WaitUntil _ -> fail "fixture unexpectedly contains a barrier") (Host.instructions output)
    pulses <- Firmware.execute commands
    originalPulses <- Firmware.pulses (Sim.tags profile) (Command.objectId 7) (Host.instructions original)
    check "dictionary IDs and clock frequency reach emitted motor pulses"
        (length pulses == 80 && all ((== Steps.Forward) . fst) pulses
            && and [abs (Clock.tickCount t - 12 * Clock.tickCount old) <= 6
                | ((_,t),(_,old)) <- zip pulses originalPulses])
    putStrLn "dictionary: compressed JSON, complete schemas, signed IDs and configured device clock reach firmware pulses"
