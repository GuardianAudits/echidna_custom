-- | What the hub writes: its log, one file per break, and the status. A shard
-- without a hub writes the same for itself.
module Echidna.Cluster.Hub.Files
  ( createHubDirectory
  , openRecords
  , storeRecords
  , writeStatus
  , breakFile
  ) where

import Control.Monad (forM_, unless)
import Data.Aeson (ToJSON, encodeFile, object, (.=))
import Data.List (foldl')
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>), (<.>))

import Echidna.Cluster.Hub.Log
import Echidna.Cluster.Hub.State
import Echidna.Types.Cluster

createHubDirectory :: FilePath -> IO ()
createHubDirectory dir = mapM_ (createDirectoryIfMissing True . (dir </>))
  ["breaks" </> "reproducers", "breaks" </> "minimized" </> "reproducers"]

-- | Open the log in a directory and rebuild the state. A new log starts with
-- the given name of the hub.
openRecords :: FilePath -> Text -> IO (Either String (HubLog, HubState))
openRecords dir fresh = openLog (dir </> "hub.log") >>= \case
  Left e -> pure (Left e)
  Right (hubLog, records) -> do
    let start = [ LogHub fresh | null records ]
        st = foldl' (flip applyRecord) (emptyHub fresh) (records <> start)
    appendLog hubLog start
    -- a crash can fall between the log and the separate files
    mapM_ (writeBreak dir) records
    pure $ Right (hubLog, st)

-- | Write what a step decided. Returns when the records are on disk.
storeRecords :: FilePath -> HubLog -> (String -> IO ()) -> [LogRecord] -> IO ()
storeRecords dir hubLog logLine records = do
  appendLog hubLog records
  forM_ records $ \record -> do
    writeBreak dir record
    case record of
      LogBreak { stored } ->
        logLine $ "BREAK " <> T.unpack stored.break'.handler <> ": "
          <> maybe "reason unknown" T.unpack stored.break'.reason <> " (" <> T.unpack stored.shard <> maybe "" ((", " <>) . T.unpack) stored.break'.foundHow <> ")"
      LogMinimized { handler, txs } ->
        logLine $ "minimized a break of " <> T.unpack handler <> " to " <> show (length txs) <> " calls"
      LogMismatch { shard, report } ->
        logLine $ "IMPORT MISMATCH on " <> T.unpack shard <> ": " <> T.unpack report.detail
      LogSequence { accepted } ->
        logLine $ "sequence " <> show accepted.number <> " from " <> T.unpack accepted.origin
          <> ": " <> T.unpack accepted.handler <> ", " <> show (length accepted.txs) <> " calls"
      _ -> pure ()

-- | One file per break with everything about it, and its calls in the corpus
-- format, to be replayed with Echidna. The minimized sequence is stored next
-- to the full one, never instead of it.
writeBreak :: FilePath -> LogRecord -> IO ()
writeBreak dir = \case
  LogBreak { stored } -> do
    let b = stored.break'
        name = breakFile b.handler b.breakId
    write (dir </> "breaks" </> name <.> "json") stored
    write (dir </> "breaks" </> "reproducers" </> name <.> "txt") b.txs
  LogMinimized { breakId, handler, txs, certificate } -> do
    let name = breakFile handler breakId
    write (dir </> "breaks" </> "minimized" </> name <.> "json") $
      object ["breakId" .= breakId, "handler" .= handler, "certificate" .= certificate, "txs" .= txs]
    write (dir </> "breaks" </> "minimized" </> "reproducers" </> name <.> "txt") txs
  _ -> pure ()
  where
    write :: ToJSON a => FilePath -> a -> IO ()
    write path content = do
      exists <- doesFileExist path
      unless exists $ replaceFile path content

replaceFile :: ToJSON a => FilePath -> a -> IO ()
replaceFile path content = encodeFile (path <.> "tmp") content >> renameFile (path <.> "tmp") path

breakFile :: Text -> Text -> FilePath
breakFile handler ident =
  T.unpack $ T.take 40 (T.map safe (T.takeWhile (/= '(') handler)) <> "-" <> T.take 16 ident
  where safe c = if c `elem` ['a'..'z'] <> ['A'..'Z'] <> ['0'..'9'] <> "_" then c else '_'

writeStatus :: FilePath -> Double -> HubState -> IO ()
writeStatus dir now st = replaceFile (dir </> "status.json") (hubStatus now st)
