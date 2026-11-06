{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Endstop (run) where

import Control.Monad (forM_,unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Foldable (toList)
import Fleetholm.Backend.Klipper.Configuration qualified as Config
import Fleetholm.Backend.Klipper.Configuration.Image qualified as Image
import Fleetholm.Backend.Klipper.Dictionary qualified as Dictionary
import Fleetholm.Backend.Klipper.Endstop qualified as Input
import Fleetholm.Backend.Klipper.Query qualified as Codec
import Fleetholm.Backend.Klipper.StepperConfiguration qualified as Stepper
import Fleetholm.Backend.Klipper.Wire qualified as W
import Fleetholm.Clock qualified as C
import Fleetholm.Diagnostic
import Fleetholm.Mechanics
import Fleetholm.Runtime.Klipper.Connection qualified as Connection
import Fleetholm.Runtime.Klipper.Query qualified as Query
import Fleetholm.Runtime.Link qualified as Link
import Fleetholm.Runtime.Replay qualified as Replay

data Switch
check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: Dictionary.Dictionary -> C.Instant C.Host -> Connection.Session link device a -> a -> IO ()
run dictionary now connection metadata = do
    let at = Span (Source "switch.cfg" 1) 1 1
        spec = Image.Endstop (Located at "limit") (Located at "PA6") True
        build = Image.endstop spec :: Image.Build device (Input.Input Switch device)
        Report _ compiled = Image.compile at dictionary Stepper.RoundUpNominal (Config.identity 42) build
    image <- right compiled
    let input = Image.bindings image
        query = Codec.Endstop input
        reply oid homing clock level = B.concat (map (W.encodeWord32 W.NativeBits) [23,oid,homing,clock,level])
        Report _ collision = Image.compile at dictionary Stepper.RoundUpNominal (Config.identity 42)
            ((,) <$> Image.endstop spec <*> Image.endstop (spec {Image.endstopLabel=Located at "other"}))
    check "endstop participates in shared pin admission"
        (case collision of Left faults -> length (filter ((== "pin-conflict") . diagnosticCode) (toList faults)) == 2; _ -> False)
    check "endstop setup allocates an object and preserves pin and pull-up"
        (Input.number input == 0 && case Image.creation image of
            [_,setup,_] -> W.payloadBytes setup == B.pack [20,0,6,1]
            _ -> False)
    check "restart disables sampling without referencing an allocated trigger object"
        (map W.payloadBytes (Image.restart image) == [B.pack [21,0,0,0,0,0,0,0,0]])
    tags <- right (Codec.resolve query dictionary)
    check "endstop query names its sensor" (Codec.encodeRequest tags == B.pack [22,0])
    forM_ [(homing,clock,level) | homing <- [0,1], clock <- [0,maxBound], level <- [0,1]] $ \(homing,clock,level) -> do
        sample <- right (Codec.decodeResponse tags (reply 0 homing clock level))
        check "raw endstop fields survive without inventing a homing result or timestamp"
            (Codec.reportedHoming sample == (homing == 1)
                && C.wireValue (Codec.reportedNextClock sample) == clock && Codec.pinHigh sample == (level == 1))
    check "another endstop cannot answer this query"
        (Codec.decodeResponse tags (reply 1 0 0 1) == Left (Codec.UnexpectedObject 0 1))
    check "endstop codec rejects noncanonical flags, object overflow, truncation and trailing data"
        (Codec.decodeResponse tags (reply 0 2 0 1) == Left (Codec.InvalidFlag Codec.HomingFlag 2)
            && Codec.decodeResponse tags (reply 0 0 0 2) == Left (Codec.InvalidFlag Codec.PinValue 2)
            && Codec.decodeResponse tags (reply 256 0 0 1) == Left (Codec.InvalidObject 256)
            && isLeft (Codec.decodeResponse tags (B.pack [23,0,1]))
            && isLeft (Codec.decodeResponse tags (reply 0 0 0 1 <> B.singleton 0)))
    owner <- right (Query.begin query metadata now (C.after (seconds 5) now) connection)
    let (issued,writing) = Query.run owner (Query.service now Replay.Contiguous)
    output <- right issued >>= \case Link.Emit value -> pure value; other -> fail (show other)
    (frame,_) <- right (W.decodeFrame (Link.bytes output))
    let receivedAt = C.after (seconds (1/100)) now
        incoming bytes state = do
            payload <- right (W.payload bytes)
            let (received,next) = Query.run state (Query.receive receivedAt
                    (W.encodeFrame (W.frame (W.nextSequence (W.frameSequence frame)) payload)))
            _ <- right received
            pure next
    unrelated <- incoming (reply 1 0 0 1) writing
    check "unrelated switch reports cannot finish the owned query" (Query.result unrelated == Nothing)
    answered <- incoming (reply 0 1 maxBound 0) unrelated
    check "endstop response still waits for the local write callback" (Query.result answered == Nothing)
    let (callback,settled) = Query.run answered (Query.complete receivedAt (Link.identifier output) Link.Submitted)
    _ <- right callback
    sample <- maybe (fail "missing endstop observation") pure (Query.result settled)
    check "endstop observation retains its causal host bracket and raw low pin"
        (Query.issuedAt sample == now && Query.receivedAt sample == receivedAt
            && not (Codec.pinHigh (Query.reading sample)) && Codec.reportedHoming (Query.reading sample))
