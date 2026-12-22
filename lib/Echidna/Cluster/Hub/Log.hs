{-# LANGUAGE CPP #-}

-- | The hub's append-only log: one JSON record per line, on disk before
-- anything is acknowledged.
module Echidna.Cluster.Hub.Log
  ( HubLog
  , openLog
  , parseLog
  , appendLog
  , closeLog
  ) where

import Control.Monad (when)
import Data.Aeson (eitherDecodeStrict', encode)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as LBS
import System.Directory (doesFileExist)
import System.IO (Handle, IOMode(..), hClose, hFlush, hSetFileSize, openBinaryFile, withBinaryFile)

#ifndef mingw32_HOST_OS
import Control.Exception (bracket)
import System.FilePath (takeDirectory)
import System.Posix.IO (OpenMode(ReadOnly), closeFd, defaultFileFlags, openFd)
import System.Posix.Unistd (fileSynchronise)
#endif

import Echidna.Cluster.Hub.State (LogRecord)

data HubLog = HubLog
  { path :: FilePath
  , handle :: Handle
  }

-- | Open the log for appending and return its records. A last line that was
-- cut off by a crash was never acknowledged, so it is removed. Damage anywhere
-- else is an error.
openLog :: FilePath -> IO (Either String (HubLog, [LogRecord]))
openLog path = do
  exists <- doesFileExist path
  content <- if exists then BS.readFile path else pure ""
  case parseLog content of
    Left e -> pure $ Left $ "the hub log is damaged. " <> path <> ", " <> e
    Right (records, size) -> do
      when (size < BS.length content) $
        withBinaryFile path ReadWriteMode $ \h -> hSetFileSize h (fromIntegral size)
      handle <- openBinaryFile path AppendMode
      syncFile path
      syncDirectoryOf path
      pure $ Right (HubLog { path, handle }, records)

-- | The records, and the length of the part they are from: a last line without
-- an end is left out.
parseLog :: BS.ByteString -> Either String ([LogRecord], Int)
parseLog content = (, BS.length whole) <$> traverse parse (zip [1 :: Int ..] (BSC.lines whole))
  where
    (whole, _) = BS.breakEnd (== 0x0a) content
    parse (n, line) = either (\e -> Left $ "line " <> show n <> ": " <> e) Right (eitherDecodeStrict' line)

-- | Append records; returns when they are on disk.
appendLog :: HubLog -> [LogRecord] -> IO ()
appendLog _ [] = pure ()
appendLog hubLog records = do
  mapM_ (\r -> LBS.hPut hubLog.handle (encode r <> "\n")) records
  hFlush hubLog.handle
  syncFile hubLog.path

closeLog :: HubLog -> IO ()
closeLog hubLog = hClose hubLog.handle

-- | fsync, through a descriptor of its own: it covers all data of the file.
syncFile :: FilePath -> IO ()
syncDirectoryOf :: FilePath -> IO ()
#ifdef mingw32_HOST_OS
syncFile _ = pure ()
syncDirectoryOf _ = pure ()
#else
syncFile path = bracket (openFd path ReadOnly defaultFileFlags) closeFd fileSynchronise
syncDirectoryOf = syncFile . takeDirectory
#endif
