{-# LANGUAGE OverloadedStrings #-}
-- Local development adapter, deliberately not a full Moonraker implementation.
-- Author: Carter Schonwald
module Fleetholm.Chrome.Moonraker.Development (serve, withApplication) where

import Control.Concurrent
import Control.Concurrent.STM
import Control.Exception (bracket, catch)
import Control.Monad (forever, forM_)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Foldable (toList)
import Data.Sequence qualified as Seq
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTimeNSec)
import Network.HTTP.Types
import Network.Wai qualified as Wai
import Network.Wai.Application.Static (staticApp, defaultFileServerSettings)
import Network.Wai.Handler.Warp qualified as Warp
import Network.Wai.Handler.WebSockets (websocketsOr)
import Network.WebSockets qualified as WS
import System.Info qualified as System
import Fleetholm.Chrome.Moonraker.Protocol qualified as RPC
import Fleetholm.Chrome.Moonraker.Objects qualified as Objects
import Fleetholm.Chrome.Moonraker.Diagnostics qualified as Diagnostics
import Fleetholm.Clock qualified as Clock
import Fleetholm.Diagnostic qualified as D
import Fleetholm.GCode.Klipper qualified as G
import Fleetholm.Host.Simulation qualified as Sim
import Fleetholm.Host.Simulation.Controller qualified as C
import Fleetholm.Mechanics

type Answer = Either RPC.Fault Value
type Generation = Integer
data Job = Job !Generation !Text !(TMVar Answer)
data Lifecycle = Stop | Restart
data Entry = Entry !Integer !Double !Text !Text
data Service = Service
    { controller :: !(MVar (Generation,C.Controller)), jobs :: !(TBQueue Job)
    , journal :: !(TVar (Integer,Seq.Seq Entry)), identifiers :: !(TVar Integer)
    , profile :: !Sim.Profile }

now :: IO (Clock.Instant Clock.Host)
now = Clock.hostTime . seconds . (/1000000000) . fromIntegral <$> getMonotonicTimeNSec
eventTime :: Clock.Instant Clock.Host -> Double
eventTime = fromRational . inSeconds . Clock.timeCoordinate
fault :: C.Problem -> RPC.Fault
fault = RPC.Fault (-32000) . Diagnostics.problem
ok :: Answer
ok = Right (String "ok")

-- The worker owns G-code ordering. Queries and emergency stop do not queue
-- behind M400. A generation cut invalidates queued and running pre-stop work,
-- including when restart follows before the worker wakes.
withApplication :: FilePath -> (Wai.Application -> IO a) -> IO a
withApplication directory use = do
    config <- either fail pure Sim.coreXY
    initialTime <- now
    state <- newMVar (0,C.begin (Sim.planner config) initialTime)
    pending <- newTBQueueIO 64
    history <- newTVarIO (0,Seq.empty)
    counter <- newTVarIO 0
    let service = Service state pending history counter config
    bracket (forkIO (worker service)) killThread $ \_ ->
        use (websocketsOr WS.defaultConnectionOptions (socket service) (http service directory))

serve :: Int -> FilePath -> IO ()
serve port directory = withApplication directory $ \application -> do
    putStrLn ("Fleetholm nominal simulation: http://127.0.0.1:" ++ show port)
    putStrLn "No physical printer is connected. UI preferences are read-only development defaults."
    Warp.runSettings (Warp.setHost "127.0.0.1" (Warp.setPort port Warp.defaultSettings)) application

observe :: Service -> IO (Clock.Instant Clock.Host,C.Controller)
observe service = modifyMVar (controller service) $ \(generation,current) -> do
    at <- now
    advanced <- either (fail . show) pure (C.advance at current)
    pure ((generation,advanced),(at,advanced))

record :: Service -> Text -> Text -> IO ()
record service kind message = do
    timestamp <- realToFrac <$> getPOSIXTime
    atomically $ modifyTVar' (journal service) $ \(serial,entries) ->
        let appended = entries Seq.|> Entry serial timestamp kind message
        in (serial+1,Seq.drop (max 0 (Seq.length appended-1000)) appended)

-- Only a standalone lifecycle command bypasses script ordering. Use the
-- dialect parser so spelling, comments and line numbers have one meaning on
-- both transports. Multi-command scripts retain their execution order.
scriptLifecycle :: Text -> Maybe Lifecycle
scriptLifecycle script = case G.parseBlock "mainsail-console" script of
    D.Report _ (Right (G.Block [command])) -> commandLifecycle command
    _ -> Nothing

commandLifecycle :: G.Command -> Maybe Lifecycle
commandLifecycle command = case G.commandName command of
    "M112" -> Just Stop
    "RESTART" -> Just Restart
    _ -> Nothing

changeLifecycle :: Service -> Lifecycle -> IO Answer
changeLifecycle service action = do
    result <- modifyMVar (controller service) $ \(generation,current) -> do
        at <- now
        let changed = case action of
                Restart -> Right (C.begin (Sim.planner (profile service)) at)
                Stop -> C.stop at current
        case changed of
            Left problem -> pure ((generation,current),Left (fault problem))
            Right next -> pure ((generation+1,next),ok)
    record service "response" (case action of
        Restart -> "// Nominal simulation reset"
        Stop -> "// Nominal simulation stopped")
    pure result

submit :: Service -> Text -> IO (Either RPC.Fault (TMVar Answer))
submit service script = do
    (generation,_) <- readMVar (controller service)
    atomically $ do
        full <- isFullTBQueue (jobs service)
        if full then pure (Left (RPC.Fault (-32000) "Command queue is full")) else do
            receipt <- newEmptyTMVar
            writeTBQueue (jobs service) (Job generation script receipt)
            pure (Right receipt)

worker :: Service -> IO ()
worker service = forever $ do
    Job generation script receipt <- atomically (readTBQueue (jobs service))
    result <- linesOfScript generation (zip [1..] (T.lines script))
    -- A rejected later line does not erase previously admitted work. Flush its
    -- tail even on failure; the first error remains the request's result.
    flushed <- update generation C.flush
    let answer = result >> flushed
    case answer of
        Left (RPC.Fault _ message) -> record service "response" ("!! " <> message)
        Right _ -> pure ()
    atomically (putTMVar receipt answer)
  where
    update generation action = do
        (warnings,result) <- modifyMVar (controller service) $ \(actual,current) -> do
            at <- now
            if actual /= generation then pure ((actual,current),([],Left cancelled)) else
                case C.advance at current of
                    Left problem -> pure ((actual,current),([],Left (fault problem)))
                    Right advanced -> case action advanced of
                        C.Report notices (Left problem) -> pure ((actual,advanced),(notices,Left (fault problem)))
                        C.Report notices (Right next) -> pure ((actual,next),(notices,ok))
        forM_ warnings (record service "response" . ("// " <>) . Diagnostics.notice)
        pure result
    linesOfScript _ [] = pure ok
    linesOfScript generation ((lineNumber,line):rest) = do
        record service "command" line
        case D.runValidation (G.parseLine (D.Source "mainsail-console" lineNumber) line) of
            D.Report warnings parsed -> do
                forM_ warnings (record service "response" . Diagnostics.diagnostic)
                result <- case parsed of
                    Left problems -> pure (Left (RPC.Fault (-32000) (T.intercalate "\n" (map Diagnostics.diagnostic (toList problems)))))
                    Right commands -> runCommands generation commands
                case result of Left problem -> pure (Left problem); Right _ -> linesOfScript generation rest
    runCommands _ [] = pure ok
    runCommands generation (command:rest) = do
        result <- case commandLifecycle command of
            Just action -> changeLifecycle service action
            Nothing -> case G.commandName command of
                "M114" -> do
                    (_,current) <- observe service
                    record service "response" ("// Admitted G-code position: " <> T.pack (show (G.logicalPosition (C.admitted current))))
                    pure ok
                _ -> update generation (C.offer command)
        waited <- if G.commandName command == "M400" && result == ok then waitUntilDone generation else pure result
        case waited of Left problem -> pure (Left problem); Right _ -> runCommands generation rest
    waitUntilDone generation = do
        status <- modifyMVar (controller service) $ \(actual,current) -> do
            at <- now
            pure ((actual,current), if actual /= generation || C.halted current
                then Left cancelled else Right (at >= C.deadline current))
        case status of
            Left problem -> pure (Left problem)
            Right True -> pure ok
            Right False -> threadDelay 10000 >> waitUntilDone generation
    cancelled = RPC.Fault (-32000) "Command cancelled by stop or restart"

objects :: Service -> C.Controller -> Object
objects service = Objects.status (Sim.planner (profile service))

-- Read requests are deliberately small. Capabilities absent from this adapter
-- remain errors; advertising an empty file store or synthetic temperatures would
-- misrepresent implementation progress.
query :: Service -> Integer -> Text -> Object -> IO Answer
query service connection name arguments = do
    (at,current) <- observe service
    let state = Objects.stateName current
        status = objects service current
        list key = Right (object [key .= ([] :: [Value])])
    case name of
        "server.connection.identify" -> pure (Right (object ["connection_id" .= connection]))
        "server.info" -> pure (Right (object
            ["klippy_connected" .= True,"klippy_state" .= state,"components" .= [String "klippy_apis"]
            ,"failed_components" .= ([] :: [Value]),"registered_directories" .= ([] :: [Value])
            ,"warnings" .= [Objects.message current],"moonraker_version" .= String "Fleetholm development adapter"
            ,"api_version" .= ([1,0,0] :: [Int]),"api_version_string" .= String "1.0.0"]))
        "server.config" -> pure (Right (object ["config" .= object [],"orig" .= object []]))
        "printer.info" -> pure (Right (object ["state" .= state,"state_message" .= Objects.message current
            ,"hostname" .= Objects.developmentName,"app" .= String "Fleetholm"
            ,"software_version" .= String "0.1.0.0-development","cpu_info" .= System.arch]))
        "printer.objects.list" -> pure (Right (object ["objects" .= map Key.toText (KM.keys status)]))
        "printer.objects.query" -> pure $ do
            requested <- RPC.objectParameter "objects" arguments
            selected <- RPC.select requested status
            Right (object ["status" .= Object selected,"eventtime" .= eventTime at])
        "printer.gcode.help" -> pure (Right Objects.help)
        "server.temperature_store" -> pure (Right (object []))
        "server.gcode_store" -> do
            (_,entries) <- readTVarIO (journal service)
            pure (Right (object ["gcode_store" .= map entryJSON (toList entries)]))
        "server.database.list" -> pure (Right (object ["namespaces" .= [String "mainsail",String "maintenance"]]))
        "server.database.get_item" -> pure $ do
            namespace <- RPC.textParameter "namespace" arguments
            value <- case namespace of
                "mainsail" -> Right (object ["general" .= object ["printername" .= Objects.developmentName]])
                "maintenance" -> Right (object [])
                _ -> Left (RPC.Fault 404 "Unknown development preference namespace")
            Right (object ["namespace" .= namespace,"key" .= Null,"value" .= value])
        "server.webcams.list" -> pure (list "webcams")
        "machine.system_info" -> pure (Right (object ["system_info" .= object
            ["cpu_info" .= object ["model" .= System.arch],"distribution" .= object ["name" .= System.os]]]))
        "machine.proc_stats" -> pure (Right (object ["throttled_state" .= Null]))
        "printer.emergency_stop" -> changeLifecycle service Stop
        "printer.restart" -> changeLifecycle service Restart
        _ -> pure (Left (RPC.Fault (-32601) ("Not implemented by the development adapter: " <> name)))

entryJSON :: Entry -> Value
entryJSON (Entry _ timestamp kind message) = object ["time" .= timestamp,"type" .= kind,"message" .= message]

socket :: Service -> WS.ServerApp
socket service pending
    | WS.requestPath (WS.pendingRequest pending) /= "/websocket" = WS.rejectRequest pending "Unknown WebSocket path"
    | otherwise = do
        connection <- WS.acceptRequest pending
        connectionId <- atomically $ do
            identifier <- readTVar (identifiers service)
            writeTVar (identifiers service) (identifier+1)
            pure identifier
        serial <- newMVar ()
        selection <- newTVarIO KM.empty
        responses <- newTBQueueIO 65
        (initialEntry,_) <- readTVarIO (journal service)
        cursor <- newTVarIO initialEntry
        let send value = withMVar serial (\_ -> WS.sendTextData connection (encode value))
            answer request result = forM_ (RPC.reply request result) send
            replies = forever $ do
                (request,receipt) <- atomically (readTBQueue responses)
                atomically (readTMVar receipt) >>= answer request
            updates = forever $ do
                threadDelay 100000
                -- Serialize sampling with sending so a newer query response
                -- cannot be followed by an older sampled notification.
                withMVar serial $ \_ -> do
                    wanted <- readTVarIO selection
                    (at,current) <- observe service
                    case RPC.select wanted (objects service current) of
                        Right selected | not (KM.null selected) -> WS.sendTextData connection (encode
                            (RPC.notify "notify_status_update" [Object selected,toJSON (eventTime at)]))
                        _ -> pure ()
                    fresh <- atomically $ do
                        previous <- readTVar cursor
                        (next,entries) <- readTVar (journal service)
                        writeTVar cursor next
                        pure [message | Entry index _ "response" message <- toList entries,index >= previous]
                    forM_ fresh (WS.sendTextData connection . encode . RPC.notify "notify_gcode_response" . (:[]) . String)
            receive = forever $ do
                bytes <- WS.receiveData connection
                case RPC.decodeRequest bytes of
                    Left problem -> send (RPC.failure problem)
                    Right request -> case RPC.method request of
                        "printer.gcode.script" -> case RPC.params request >>= RPC.textParameter "script" of
                            Left problem -> answer request (Left problem)
                            Right script | Just action <- scriptLifecycle script -> changeLifecycle service action >>= answer request
                            Right script -> do
                                full <- atomically (isFullTBQueue responses)
                                if full then answer request (Left (RPC.Fault (-32000) "Response queue is full"))
                                else submit service script >>= \case
                                    Left problem -> answer request (Left problem)
                                    Right receipt -> atomically (writeTBQueue responses (request,receipt))
                        "printer.objects.subscribe" -> withMVar serial $ \_ -> do
                            (at,current) <- observe service
                            let result = do
                                    wanted <- RPC.params request >>= RPC.objectParameter "objects"
                                    selected <- RPC.select wanted (objects service current)
                                    pure (wanted,object ["status" .= Object selected,"eventtime" .= eventTime at])
                            case result of
                                Left problem -> forM_ (RPC.reply request (Left problem)) (WS.sendTextData connection . encode)
                                Right (wanted,value) -> do
                                    atomically (writeTVar selection wanted)
                                    forM_ (RPC.reply request (Right value)) (WS.sendTextData connection . encode)
                        _ -> withMVar serial $ \_ -> do
                            result <- either (pure . Left) (query service connectionId (RPC.method request)) (RPC.params request)
                            forM_ (RPC.reply request result) (WS.sendTextData connection . encode)
        let closed :: WS.ConnectionException -> IO ()
            closed _ = pure ()
        WS.withPingThread connection 30 (pure ()) $
            bracket ((,) <$> forkIO (updates `catch` closed) <*> forkIO (replies `catch` closed))
                (\(a,b) -> killThread a >> killThread b) (const (receive `catch` closed))

http :: Service -> FilePath -> Wai.Application
http service directory request respond = case (Wai.requestMethod request,Wai.pathInfo request) of
    ("GET",["server","info"]) -> query service 0 "server.info" KM.empty >>= json
    ("GET",["printer","info"]) -> query service 0 "printer.info" KM.empty >>= json
    ("POST",["printer","gcode","script"]) -> do
        body <- Wai.strictRequestBody request
        case eitherDecode body of
            Right (Object fields) -> case RPC.textParameter "script" fields of
                Left problem -> json (Left problem)
                Right script | Just action <- scriptLifecycle script -> changeLifecycle service action >>= json
                Right script -> submit service script >>= either (json . Left) (\receipt -> atomically (readTMVar receipt) >>= json)
            _ -> json (Left (RPC.Fault (-32700) "Expected JSON object"))
    ("POST",["printer","emergency_stop"]) -> changeLifecycle service Stop >>= json
    ("POST",["printer","restart"]) -> changeLifecycle service Restart >>= json
    (_,"server":_) -> json (Left (RPC.Fault 404 "HTTP endpoint not implemented"))
    (_,"printer":_) -> json (Left (RPC.Fault 404 "HTTP endpoint not implemented"))
    (verb,path) | verb `elem` ["GET","HEAD"], path `elem` browserRoutes ->
        staticApp (defaultFileServerSettings directory)
            request {Wai.pathInfo=["index.html"],Wai.rawPathInfo="/index.html"} respond
    _ -> staticApp (defaultFileServerSettings directory) request respond
  where
    -- Mainsail uses history routing: a fresh navigation must load its document.
    -- Explicit routes avoid returning HTML for missing assets or API endpoints.
    browserRoutes = map (:[]) ["allPrinters","cam","console","heightmap","files"
        ,"viewer","history","timelapse","config"] ++ [["settings","machine"]]
    json result = respond (Wai.responseLBS (either (const status400) (const status200) result)
        [(hContentType,"application/json")] (encode (either
            (\(RPC.Fault code message) -> object ["error" .= object ["code" .= code,"message" .= message]])
            (\value -> object ["result" .= value]) result)))
