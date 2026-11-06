-- Author: Carter Schonwald
module Main (main) where

import Fleetholm.Chrome.Moonraker.Development qualified as Development
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (hSetBuffering, stdout, BufferMode (LineBuffering))
import Text.Read (readMaybe)

main :: IO ()
main = do
    hSetBuffering stdout LineBuffering
    args <- getArgs
    case args of
        ["--mainsail",directory] -> Development.serve 7125 directory
        ["--mainsail",directory,"--port",raw] | Just port <- readMaybe raw, port > 0, port < 65536 ->
            Development.serve port directory
        _ -> die "Usage: fleetholm-desktop --mainsail DIRECTORY [--port PORT]\nDevelopment simulation only; no physical device is connected."
