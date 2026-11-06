{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Trigger (run) where

import Control.Monad (forM_,unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word32)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Endstop qualified as E
import Fleetholm.Backend.Klipper.StepperCommand qualified as S
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Trigger qualified as T
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Mechanics (seconds)
import Fleetholm.Runtime.Klipper.Trigger.Protocol qualified as P

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
wire :: [Word32] -> B.ByteString
wire = B.concat . map (W.encodeWord32 W.NativeBits)

run :: IO ()
run = do
    dictionary <- B.readFile "test/fixtures/protocol/stepper-dictionary.json" >>= right . Dictionary.parse
    let at = Span (Source "trigger.cfg" 1) 1 1
        Report _ compiled = Image.compile at dictionary Stepper.RoundUpNominal (Config.identity 42)
            ((,) <$> Image.trigger (Located at "stop-group")
                 <*> Image.endstop (Image.Endstop (Located at "switch") (Located at "PA6") True))
    image <- right compiled
    let (group,input) = Image.bindings image
    check "trigger and switch use the shared allocation namespace"
        (T.number group == 0 && E.number input == 1
            && map W.payloadBytes (Image.creation image) == map wire [[3,2],[24,0],[20,1,6,1],[4,42]])
    check "restart clears old trigger callbacks and disables switch sampling"
        (map W.payloadBytes (Image.restart image) == map wire [[25,0,0,0,0],[21,1,0,0,0,0,0,0,0]])
    tags <- right (T.resolve dictionary)
    check "ordered start, motor attachment, timeout and explicit trigger encode actual firmware fields"
        ([T.encode tags group (T.Start (C.wireTick 1200000) 360000 T.commsTimeout)
         ,T.encodeStop tags group (S.objectId 2)
         ,T.encode tags group (T.SetTimeout (C.wireTick 4200000))
         ,T.encode tags group (T.Fire T.hostRequest)]
         == map wire [[25,0,1200000,360000,4],[28,2,0],[26,0,4200000],[27,0,2]])
    setup <- right (E.resolveSetup dictionary)
    samples <- right (E.sampling 180 4 12000 False)
    check "endstop arms against the selected trigger group and polarity"
        (E.encodeArm setup input (C.wireTick 1200000) samples group T.endstopHit
            == wire [21,1,1200000,180,4,12000,0,0,1])
    check "sampling cannot silently select firmware's disable branch or zero-period loops"
        (all isLeft [E.sampling 180 0 12000 False,E.sampling 0 4 12000 False,E.sampling 180 4 0 False])
    single <- right (E.sampling 0 1 12000 True)
    check "single-sample triggering does not require an unused oversampling period"
        (E.encodeArm setup input (C.wireTick 1200000) single group T.endstopHit
            == wire [21,1,1200000,0,1,12000,1,0,1])
    triggerOnly <- B.readFile "test/fixtures/protocol/trigger-only-dictionary.json" >>= right . Dictionary.parse
    timing <- right (P.schedule (C.tick 1200000) 360000 1200000)
    let watchdog = P.Plan group P.NoEndstop (P.motor (S.objectId 2) :| []) timing
        prepare plan = P.prepare plan triggerOnly (C.hostTime (seconds 0))
            (C.hostTime (seconds 1)) (C.hostTime (seconds 5))
    _ <- right (prepare watchdog)
    check "watchdog-only preparation needs no endstop schemas; selecting an endstop still requires them"
        (isLeft (prepare watchdog {P.detection=P.OnEndstop input samples}))
    -- No inference from clock=0: task reports can wrap to zero, while explicit
    -- trigger replies always contain zero. The wire has no origin discriminator.
    forM_ [(active,reason,clock) | active <- [0,1], reason <- [0..255], clock <- [0,1200500,maxBound]] $ \(active,reason,clock) -> do
        report <- right (T.decodeReport tags group (wire [29,0,active,reason,clock]))
        check "reports retain all reason bytes and raw clocks without invented provenance"
            (T.canTrigger report == (active == 1) && T.reasonCode (T.triggerReason report) == fromIntegral reason
                && C.wireValue (T.reportedClock report) == clock)
    check "report routing and field validation reject unrelated or malformed messages"
        (T.decodeReport tags group (wire [29,1,0,1,0]) == Left (T.UnexpectedObject 0 1)
            && T.decodeReport tags group (wire [29,256,0,1,0]) == Left (T.InvalidObject 256)
            && T.decodeReport tags group (wire [29,0,2,1,0]) == Left (T.InvalidFlag 2)
            && T.decodeReport tags group (wire [29,0,0,256,0]) == Left (T.InvalidReason 256)
            && isLeft (T.decodeReport tags group (wire [29,0,0,1]))
            && isLeft (T.decodeReport tags group (wire [29,0,0,1,0,0]))
            && T.decodeReport tags group (wire [23,0,0,0,1]) == Left (T.UnexpectedResponse 23))
