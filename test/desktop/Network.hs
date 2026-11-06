{-# LANGUAGE OverloadedStrings #-}
-- Real loopback WebSocket integration, including stop during a pending barrier.
-- Author: Carter Schonwald
module Network (run) where

import Control.Monad (unless, forM_)
import Control.Concurrent (threadDelay)
import Data.Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Lazy qualified as BL
import Data.Text qualified as T
import Fleetholm.Chrome.Moonraker.Development qualified as Server
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai qualified as Wai
import Network.WebSockets qualified as WS
import Network.Wai.Test qualified as HTTP
import Network.HTTP.Types (status200, status404)
import System.Timeout (timeout)

check :: String -> Bool -> IO ()
check label condition = unless condition (fail label)
get :: Key -> Value -> Value
get key (Object fields) = maybe Null id (KM.lookup key fields)
get _ _ = Null
send :: WS.Connection -> Int -> String -> Value -> IO ()
send connection identifier method arguments = WS.sendTextData connection (encode (object
    ["jsonrpc" .= String "2.0","id" .= identifier,"method" .= method,"params" .= arguments]))
receive :: WS.Connection -> IO Value
receive connection = do
    received <- timeout 3000000 (WS.receiveData connection :: IO BL.ByteString)
    maybe (fail "WebSocket response timed out") (either fail pure . eitherDecode) received
response :: WS.Connection -> Int -> IO Value
response connection identifier = do
    values <- responses connection [identifier]
    maybe (fail "missing response") pure (lookup identifier values)

responses :: WS.Connection -> [Int] -> IO [(Int,Value)]
responses connection identifiers = do
    completed <- timeout 3000000 (collect identifiers)
    maybe (fail "expected request responses did not arrive") pure completed
  where
    collect [] = pure []
    collect pending = do
        value <- receive connection
        case [i | i <- pending, get "id" value == toJSON i] of
            [] -> collect pending
            identifier:_ -> ((identifier,value):) <$> collect (filter (/= identifier) pending)

run :: IO ()
run = do
    Server.withApplication "test/fixtures/desktop" $ \application -> do
        root <- HTTP.runSession (HTTP.request (HTTP.setPath HTTP.defaultRequest "/")) application
        forM_ ["/console","/viewer","/config","/settings/machine"] $ \path -> do
            direct <- HTTP.runSession (HTTP.request (HTTP.setPath HTTP.defaultRequest path)) application
            check "direct SPA navigation serves the application document"
                (HTTP.simpleStatus direct == status200 && HTTP.simpleBody direct == HTTP.simpleBody root)
        missing <- HTTP.runSession (HTTP.request (HTTP.setPath HTTP.defaultRequest "/assets/missing.js")) application
        check "missing assets remain 404 instead of receiving HTML" (HTTP.simpleStatus missing == status404)
    websocket
    urgentScripts
    ordinaryScripts

httpScript :: Wai.Application -> T.Text -> IO Value
httpScript application script = do
    result <- timeout 3000000 $ HTTP.runSession
        (HTTP.srequest (HTTP.SRequest
            ((HTTP.setPath HTTP.defaultRequest "/printer/gcode/script") {Wai.requestMethod="POST"})
            (encode (object ["script" .= String script])))) application
    reply <- maybe (fail ("HTTP script timed out: " ++ show script)) pure result
    either fail pure (eitherDecode (HTTP.simpleBody reply))

waitForBarrier :: WS.Connection -> IO ()
waitForBarrier connection = do
    entered <- timeout 3000000 loop
    maybe (fail "worker did not enter the blocking script") pure entered
  where
    loop = do
        send connection 2 "server.gcode_store" (object [])
        value <- response connection 2
        case get "gcode_store" (get "result" value) of
            Array entries | any (\entry -> get "type" entry == String "command"
                                && get "message" entry == String "M400") entries -> pure ()
            _ -> threadDelay 1000 >> loop

-- The worker is occupied for much longer than the response timeout. Test the
-- HTTP handler and a real WebSocket connection against the same application.
-- Each case gets its own controller, so neither resets nor failed cases leak.
urgentScripts :: IO ()
urgentScripts = do
    forM_ [False,True] $ \overHTTP ->
        forM_ [("M112","shutdown"),("m112 ; stop","shutdown")
              ,("; comment\nN7 M112*0\n","shutdown")
              ,("RESTART","ready"),("restart ; reset","ready")] $ \(script,state) ->
            Server.withApplication "." $ \application ->
                Warp.testWithApplication (pure application) $ \port ->
                    WS.runClient "127.0.0.1" port "/websocket" $ \connection -> do
                        send connection 1 "printer.gcode.script"
                            (object ["script" .= String "G4 P60000\nM400"])
                        waitForBarrier connection
                        let label = (if overHTTP then "HTTP " else "WebSocket ") ++ show script
                        putStrLn ("checking lifecycle script: " ++ label)
                        (stopped,cancelled) <- if overHTTP then do
                            value <- httpScript application script
                            previous <- response connection 1
                            pure (value,previous)
                          else do
                            send connection 3 "printer.gcode.script" (object ["script" .= String script])
                            replies <- responses connection [1,3]
                            stopped <- maybe (fail "missing lifecycle response") pure (lookup 3 replies)
                            previous <- maybe (fail "missing cancellation response") pure (lookup 1 replies)
                            pure (stopped,previous)
                        check (label ++ " completes immediately") (get "result" stopped == String "ok")
                        check (label ++ " cancels older work") (get "error" cancelled /= Null)
                        send connection 4 "printer.info" (object [])
                        info <- response connection 4
                        check (label ++ " installs the requested lifecycle state")
                            (get "state" (get "result" info) == String state)
    putStrLn "desktop lifecycle scripts: HTTP/WebSocket spelling equivalence and pending-barrier cancellation passed"

ordinaryScripts :: IO ()
ordinaryScripts =
    forM_ [False,True] $ \overHTTP ->
        forM_ [("; M112",False,"ready",0),("M1120",True,"ready",0)
              ,("SAVE_GCODE_STATE NAME=M112",False,"ready",0)
              ,("G1 X5\nM112",True,"shutdown",5)] $ \(script,rejected,state,x) ->
            Server.withApplication "." $ \application ->
                Warp.testWithApplication (pure application) $ \port ->
                    WS.runClient "127.0.0.1" port "/websocket" $ \connection -> do
                        reply <- if overHTTP then httpScript application script else do
                            send connection 1 "printer.gcode.script" (object ["script" .= String script])
                            response connection 1
                        check ("ordinary script result: " ++ show script) ((get "error" reply /= Null) == rejected)
                        send connection 2 "printer.info" (object [])
                        info <- response connection 2
                        check ("ordinary script lifecycle: " ++ show script)
                            (get "state" (get "result" info) == String state)
                        send connection 3 "printer.objects.query" (object ["objects" .= object ["gcode_move" .= Null]])
                        status <- response connection 3
                        check "multi-command scripts retain preceding command effects"
                            (get "position" (get "gcode_move" (get "status" (get "result" status)))
                                == toJSON ([x,0,0,0] :: [Double]))

websocket :: IO ()
websocket = Server.withApplication "." $ \application -> Warp.testWithApplication (pure application) $ \port -> do
    WS.runClient "127.0.0.1" port "/websocket" exercise
    WS.runClient "127.0.0.1" port "/websocket" $ \connection -> do
        send connection 1 "printer.objects.query" (object ["objects" .= object ["gcode_move" .= Null]])
        value <- response connection 1
        check "reconnection observes the existing controller instead of resetting it"
            (get "position" (get "gcode_move" (get "status" (get "result" value))) == toJSON ([12,0,0,0] :: [Double]))

exercise :: WS.Connection -> IO ()
exercise connection = do
        send connection 1 "printer.gcode.script" (object ["script" .= String "G1 X100 F600\nM400"])
        -- This query and stop must be serviced while the script waits. A single
        -- synchronous socket receive/execute loop fails this witness.
        send connection 2 "printer.info" (object [])
        info <- response connection 2
        check "live queries do not wait behind M400" (get "state" (get "result" info) == String "ready")
        send connection 3 "printer.emergency_stop" (object [])
        stoppedAndCancelled <- responses connection [1,3]
        stopped <- maybe (fail "missing stop response") pure (lookup 3 stoppedAndCancelled)
        check "emergency stop does not wait for motion completion" (get "result" stopped == String "ok")
        -- Wait for the cancelled script before resetting; queued old-generation
        -- commands must not revive simply because the controller becomes ready.
        cancelled <- maybe (fail "missing cancellation response") pure (lookup 1 stoppedAndCancelled)
        check "stop cancels pending script" (get "error" cancelled /= Null)
        send connection 4 "printer.restart" (object [])
        _ <- response connection 4
        send connection 5 "printer.gcode.script" (object ["script" .= String "G1 X10 F600\nG91\nG1 X300"])
        rejected <- response connection 5
        check "out-of-bounds move is a request failure" (get "error" rejected /= Null)
        check "multi-line diagnostics preserve the failing source line" $ case get "message" (get "error" rejected) of
            String message -> "mainsail-console:3:" `T.isInfixOf` message
            _ -> False
        send connection 6 "printer.gcode.script" (object ["script" .= String "G1 X2"])
        continued <- response connection 6
        check "valid relative continuation succeeds" (get "result" continued == String "ok")
        send connection 7 "printer.objects.subscribe" (object ["objects" .= object
            ["gcode_move" .= [String "position"],"motion_report" .= [String "live_position"]]])
        subscribed <- response connection 7
        let status = get "status" (get "result" subscribed)
        check "subscription reflects accepted state, without rejected mutation"
            (get "position" (get "gcode_move" status) == toJSON ([12,0,0,0] :: [Double]))
        check "field selection is respected" (get "gcode_move" status == object ["position" .= ([12,0,0,0] :: [Double])])
        update <- receive connection
        check "live subscription emits status updates" (get "method" update == String "notify_status_update")
        send connection 8 "printer.gcode.script" (object ["script" .= String "G28"])
        unsupported <- response connection 8
        check "unimplemented homing does not report success" (get "error" unsupported /= Null)
        putStrLn "desktop WebSocket integration passed"
