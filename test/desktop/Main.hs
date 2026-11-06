{-# LANGUAGE OverloadedStrings #-}
-- Author: Carter Schonwald
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value (..), object, (.=))
import Fleetholm.Chrome.Moonraker.Protocol qualified as RPC
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Host.Simulation.Controller qualified as C
import Fleetholm.IR qualified as IR
import Fleetholm.Mechanics
import Network qualified

check :: String -> Bool -> IO ()
check label ok = unless ok (fail label)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure
host :: C.Report a -> IO a
host (C.Report _ result) = right result
instant :: Rational -> Clock.Instant Clock.Host
instant = Clock.hostTime . seconds

main :: IO ()
main = do
    check "malformed JSON is a parse error" $ case RPC.decodeRequest "{" of
        Left (RPC.Fault (-32700) _) -> True
        _ -> False
    check "invalid JSON-RPC envelope cannot become a command" $ case RPC.decodeRequest "{\"method\":\"printer.emergency_stop\"}" of
        Left (RPC.Fault (-32600) _) -> True
        _ -> False
    request <- right (RPC.decodeRequest "{\"jsonrpc\":\"2.0\",\"id\":\"abc\",\"method\":\"server.info\"}")
    check "request identity is preserved" (RPC.reply request (Right (String "ok")) ==
        Just (object ["jsonrpc" .= String "2.0", "id" .= String "abc", "result" .= String "ok"]))
    notification <- right (RPC.decodeRequest "{\"jsonrpc\":\"2.0\",\"method\":\"server.info\"}")
    check "notifications produce no response" (RPC.reply notification (Right Null) == Nothing)
    badParameters <- right (RPC.decodeRequest "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"server.info\",\"params\":[]}")
    check "a parameter error must retain its request identity" $
        RPC.reply badParameters (RPC.params badParameters >> Right Null) == Just (object
            ["jsonrpc" .= String "2.0","id" .= (7 :: Int),"error" .= object
                ["code" .= (-32602 :: Int),"message" .= String "This API requires named parameters"]])
    profile <- right Sim.coreXY
    let initial = C.begin (Sim.planner profile) (instant 100)
        command input = case G.parseBlock "desktop-test" input of
            D.Report [] (Right (G.Block [c])) -> pure c
            _ -> fail "one command expected"
        offer state input = command input >>= \c -> host (C.offer c state)
    accepted <- offer initial "G1 X20 F600"
    check "acceptance is not nominal execution"
        (G.machinePosition (C.admitted accepted) == IR.XYZE 20 0 0 0
         && IR.coordinates (C.position accepted) == IR.XYZE 0 0 0 0)
    queued <- host (C.flush accepted)
    midway <- right (C.advance (instant 101) queued)
    let IR.XYZE x _ _ _ = IR.coordinates (C.position midway)
    check "nominal position follows the compiled trajectory between endpoints" (x > 9 && x < 11)
    ended <- right (C.advance (C.deadline queued) queued)
    check "deadline reaches endpoint exactly" (IR.coordinates (C.position ended) == IR.XYZE 20 0 0 0)
    let later = Clock.after (seconds 1000) (C.deadline ended)
    idle <- right (C.advance later ended)
    relative <- offer idle "G91"
    bad <- command "G1 X300"
    check "rejected input does not produce replacement state" $ case C.offer bad relative of
        C.Report _ (Left _) -> True
        _ -> False
    next <- offer relative "G1 X2" >>= host . C.flush
    check "new motion after idle starts now, not at the old compiler epoch"
        (C.deadline next > later && IR.coordinates (C.position next) == IR.XYZE 20 0 0 0)
    final <- right (C.advance (C.deadline next) next)
    check "relative continuation survives failed command" (IR.coordinates (C.position final) == IR.XYZE 22 0 0 0)
    stopped <- right (C.stop (instant 101) queued)
    frozen <- right (C.advance (instant 2000) stopped)
    check "stop freezes the current nominal position and cancels pending motion"
        (C.position frozen == C.position midway && C.halted frozen)
    rejected <- command "G1 X1"
    check "shutdown cannot admit commands" $ case C.offer rejected frozen of
        C.Report _ (Left C.Shutdown) -> True
        _ -> False
    check "time cannot run backwards" $ case C.advance (instant 99) initial of
        Left C.TimeWentBackwards -> True
        _ -> False
    putStrLn "desktop controller laws passed"
    Network.run
