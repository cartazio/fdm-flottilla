{-# LANGUAGE OverloadedStrings #-}
-- Filesystem adapter; source identity is separate from lookup/diagnostic names.
-- Author: Carter Schonwald
module Fleetholm.Host.Configuration.File (load, loadConfiguration, resolve) where

import Data.Bifunctor (first)
import Data.ByteString qualified as B
import Data.Char (toLower)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as T
import Fleetholm.Config.Klipper qualified as Config
import Fleetholm.Diagnostic
import Fleetholm.Host.Configuration.Glob qualified as Glob
import System.Directory (canonicalizePath, makeAbsolute)
import System.FilePath ((</>), takeDirectory)
import System.Info (os)
import System.IO.Error (tryIOError)

load :: FilePath -> IO (Report Config.Document)
load path = fmap Config.effective <$> loadConfiguration path

-- Retain the surviving saved layer for consumers that distinguish saved values
-- from ordinary configuration (for example configuration/status validation).
loadConfiguration :: FilePath -> IO (Report Config.Configuration)
loadConfiguration path = do
    result <- readSource path
    case result of
        Left message -> pure (runValidation (failure (Span (Source path 1) 1 1) "configuration-read" message))
        Right file -> Config.parseMain resolve file

-- The parser sorts by lookup name. Canonical identity does not affect precedence
-- or the containing directory of nested includes. Only IOExceptions are caught;
-- cancellation and other asynchronous exceptions propagate normally.
resolve :: FilePath -> Located Text -> IO (Either Text [Config.File FilePath])
resolve parent (Located _ patternText) = do
    result <- ioResult $ do
        absolute <- makeAbsolute parent
        Glob.expand (takeDirectory absolute </> T.unpack patternText)
    case result of
        Left message -> pure (Left message)
        Right paths -> sequence <$> traverse readSource paths

readSource :: FilePath -> IO (Either Text (Config.File FilePath))
readSource path = do
    result <- ioResult $ do
        name <- makeAbsolute path
        key <- canonicalizePath name
        bytes <- B.readFile name
        pure (name,key,bytes)
    pure $ do
        (name,key,bytes) <- result
        text <- first (\problem -> T.pack name <> ": " <> T.pack (show problem)) (T.decodeUtf8' bytes)
        let normalizedKey = if os == "mingw32" then map toLower key else key
            newlines = T.replace "\r" "\n" (T.replace "\r\n" "\n" text)
        pure (Config.File name normalizedKey newlines)

ioResult :: IO a -> IO (Either Text a)
ioResult action = first (T.pack . show) <$> tryIOError action
