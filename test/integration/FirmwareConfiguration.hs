{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module FirmwareConfiguration (run) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as B
import Data.Either (isLeft)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Fleetholm.Backend.Klipper.Configuration qualified as C
import Fleetholm.Backend.Klipper.Dictionary qualified as D
import Fleetholm.Backend.Klipper.Wire qualified as W

check :: String -> Bool -> IO ()
check label value = unless value (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

run :: IO ()
run = do
    bytes <- B.readFile "test/fixtures/protocol/stepper-dictionary.json"
    dictionary <- right (D.parse bytes)
    tags <- right (C.resolve dictionary)
    forM_ [C.GetConfig,C.AllocateOids 0,C.AllocateOids 255,C.FinalizeConfig (C.identity 0),C.FinalizeConfig (C.identity maxBound)] $ \command -> do
        let encoded = C.encodeCommand tags command
        check "configuration command roundtrip preserves suffix" (C.decodeCommand tags (encoded <> "tail") == Right (command,"tail"))
        forM_ [0..B.length encoded-1] $ \size ->
            check "truncated configuration command rejected" (isLeft (C.decodeCommand tags (B.take size encoded)))
    check "configuration schemas resolve dictionary command identifiers"
        (C.encodeCommand tags C.GetConfig == B.singleton 2
            && C.encodeCommand tags (C.AllocateOids 1) == B.pack [3,1]
            && C.encodeCommand tags (C.FinalizeConfig (C.identity 7)) == B.pack [4,7])
    forM_ [False,True] $ \configured -> forM_ [False,True] $ \shutdown ->
        forM_ [0,64,maxBound] $ \slots -> do
            let status = C.Status configured (C.identity maxBound) shutdown slots
                encoded = C.encodeStatus tags status
            check "configuration status retains shutdown, identity and move capacity"
                (C.decodeStatus tags (encoded <> "tail") == Right (status,"tail"))
            forM_ [0..B.length encoded-1] $ \size ->
                check "truncated configuration status rejected" (isLeft (C.decodeStatus tags (B.take size encoded)))
    check "object count cannot silently narrow"
        (isLeft (C.decodeCommand tags (B.singleton 3 <> W.encodeWord32 W.NativeBits 256)))
    forM_ [[2,0,0,64],[0,0,2,64],[0,0,0,65536]] $ \fields ->
        check "configuration status rejects non-booleans and overflowing capacity"
            (isLeft (C.decodeStatus tags (B.singleton 5 <> B.concat (map (W.encodeWord32 W.NativeBits) fields))))
    wrong <- right (D.parse (T.encodeUtf8 (T.replace "move_count=%hu" "move_count=%u" (T.decodeUtf8 bytes))))
    check "status schema is resolved in full" (isLeft (C.resolve wrong))
    check "response schema cannot resolve from the command table"
        (isLeft (D.commandId "config is_config=%c crc=%u is_shutdown=%c move_count=%hu" dictionary))
    check "command schema cannot resolve from the response table" (isLeft (D.responseId "get_config" dictionary))
    putStrLn "firmware configuration: typed commands/status, full schemas, identity preservation and field domains passed"
