{-# LANGUAGE RecordWildCards #-}

-- | The hub as a WebSocket server around "Echidna.Cluster.Hub.State".
module Echidna.Cluster.Hub.Server
  ( HubOptions(..)
  , defaultHubOptions
  , runHub
  , sameToken
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Exception (SomeException, bracket, finally, throwIO)
import Control.Monad (forM_, forever, unless, void)
import Data.Aeson (encodeFile, toJSON)
import Data.Bits (xor, (.|.))
import Data.IORef (writeIORef)
import Data.List (foldl')
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import Network.Socket (Socket)
import Network.Socket qualified as Socket
import Network.WebSockets qualified as WS
import Network.WebSockets.Connection.PingPong (defaultPingPongOptions, withPingPong)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>), (<.>))
import System.Random (randomIO)
import UnliftIO.Async (race_, withAsync)
import UnliftIO.Concurrent (forkFinally)
import UnliftIO.Exception (tryAny)

import EVM.Types (W256, keccak')

import Echidna.Cluster.Hub.Log
import Echidna.Cluster.Hub.State
import Echidna.Cluster.Protocol
import Echidna.Cluster.Transport
import Echidna.Types.Cluster (BreakReport(..), ImportedSequence(..), MismatchReport(..))

data HubOptions = HubOptions
  { host :: String
  , port :: Int
    -- ^ 0 picks a free one
  , dataDir :: FilePath
  , token :: Text
  , tls :: Maybe ServerTls
  , insecure :: Bool
    -- ^ Serve without TLS on an address that is not loopback
  , conf :: HubConf
  , helloTimeout :: Double
    -- ^ Seconds from the connection to a valid hello
  , maxConnections :: Int
  , statusInterval :: Double
  , logLine :: String -> IO ()
  }

defaultHubOptions :: FilePath -> Text -> HubOptions
defaultHubOptions dataDir token = HubOptions
  { host = "127.0.0.1", port = 7700, dataDir, token, tls = Nothing, insecure = False
  , conf = HubConf { reservationTimeout = 600, allowUnproven = False }
  , helloTimeout = 10, maxConnections = 64, statusInterval = 5, logLine = putStrLn }

data Hub = Hub
  { options :: HubOptions
  , state :: MVar HubState
    -- ^ Held while records are written, so the log has the order of the decisions
  , hubLog :: HubLog
  , outboxes :: TVar (Map.Map ConnId Outbox)
  , nextConn :: TVar ConnId
  }

data Outgoing = Message HubMessage | Hangup

data Outbox = Outbox
  { queue :: TBQueue Outgoing
  , overflown :: TVar Bool
    -- ^ The shard stopped reading; it has to reconnect
  }

-- | Run the hub until it is interrupted. The action gets the port once the
-- hub accepts connections.
runHub :: HubOptions -> (Int -> IO ()) -> IO ()
runHub options ready = do
  case options.tls of
    Nothing | not (isLoopback options.host) && not options.insecure ->
      throwIO $ userError "without a certificate the hub only listens on loopback (or use --insecure)"
    _ -> pure ()
  createDirectoryIfMissing True (options.dataDir </> "breaks" </> "reproducers")
  (hubLog, records) <- openLog (options.dataDir </> "hub.log") >>= either (throwIO . userError) pure
  flip finally (closeLog hubLog) $ do
    fresh <- newHubId
    let start = [ LogHub fresh | null records ]
    appendLog hubLog start
    let st = foldl' (flip applyRecord) (emptyHub fresh) (records <> start)
    -- a crash can fall between the log and the separate files
    forM_ [ b | LogBreak b <- records ] $ writeBreak options.dataDir
    state <- newMVar st
    outboxes <- newTVarIO mempty
    nextConn <- newTVarIO 0
    let hub = Hub {..}
    options.logLine $ "hub " <> T.unpack st.hubId <> ": " <> show (Map.size st.sequences)
      <> " sequences and " <> show (sum ((.count) <$> st.breaks)) <> " breaks from the log"
    bracket (listenOn options.host options.port) Socket.close $ \listener -> do
      actual <- Socket.socketPort listener
      ready (fromIntegral actual)
      withAsync (statusLoop hub) $ \_ -> acceptLoop hub listener
  where
    newHubId = T.drop 2 . T.pack . show . keccak' . encodeUtf8 . T.pack . show <$>
      ((,) <$> getPOSIXTime <*> (randomIO :: IO Word64))

listenOn :: String -> Int -> IO Socket
listenOn host port = do
  let hints = Socket.defaultHints { Socket.addrFlags = [Socket.AI_PASSIVE], Socket.addrSocketType = Socket.Stream }
  addrs <- Socket.getAddrInfo (Just hints) (Just host) (Just (show port))
  addr <- maybe (throwIO $ userError $ "cannot resolve " <> host) pure (firstOf addrs)
  socket <- Socket.openSocket addr
  Socket.setSocketOption socket Socket.ReuseAddr 1
  Socket.bind socket (Socket.addrAddress addr)
  Socket.listen socket 64
  pure socket
  where firstOf xs = case xs of { x:_ -> Just x; [] -> Nothing }

acceptLoop :: Hub -> Socket -> IO ()
acceptLoop hub listener = do
  active <- newTVarIO (0 :: Int)
  forever $ do
    atomically $ readTVar active >>= check . (< hub.options.maxConnections)
    -- accept fails for a while when the host runs out of descriptors
    tryAny (Socket.accept listener) >>= \case
      Left e -> hub.options.logLine ("accept: " <> show e) >> threadDelay 1000000
      Right (socket, peer) -> handle active socket peer
  where
  handle active socket peer = do
    atomically $ modifyTVar' active (+ 1)
    void $ forkFinally (serve hub socket (show peer)) $ \result -> do
      Socket.close socket
      atomically $ modifyTVar' active (subtract 1)
      case result of
        Left (e :: SomeException) -> hub.options.logLine $ show peer <> ": " <> takeWhile (/= '\n') (show e)
        Right () -> pure ()

serve :: Hub -> Socket -> String -> IO ()
serve hub socket peer = do
  Socket.setSocketOption socket Socket.KeepAlive 1
  -- one deadline for the TLS and WebSocket handshakes and the hello
  greeted <- newTVarIO False
  let deadline = do
        threadDelay (round (hub.options.helloTimeout * 1000000))
        ok <- readTVarIO greeted
        if ok then forever (threadDelay maxBound) else throwIO (userError "no valid hello in time")
  race_ deadline $ withServerStream hub.options.tls socket $ \s -> do
    conn <- WS.acceptRequest =<< WS.makePendingConnectionFromStream s.stream connectOptions
    hello <- receiveJSON conn
    if not (sameToken hub.options.token hello.token)
      then do
        hub.options.logLine $ peer <> ": wrong token"
        sendJSON conn (Rejected "wrong token")
        hangup conn
      else do
        atomically $ writeTVar greeted True
        writeIORef s.trusted True
        session hub conn peer hello

session :: Hub -> WS.Connection -> String -> Hello -> IO ()
session hub conn peer hello = do
  -- far more than credits and answers can add up to
  outbox <- Outbox <$> newTBQueueIO 10000 <*> newTVarIO False
  ident <- atomically $ do
    ident <- readTVar hub.nextConn
    writeTVar hub.nextConn (ident + 1)
    modifyTVar' hub.outboxes (Map.insert ident outbox)
    pure ident
  let
    leave = do
      atomically $ modifyTVar' hub.outboxes (Map.delete ident)
      feed hub (Left' ident)
      hub.options.logLine $ T.unpack hello.shard <> " (" <> peer <> ") left"
    nextOutgoing = do
      overflown <- readTVar outbox.overflown
      if overflown then throwSTM (userError "the shard does not read its messages") else readTBQueue outbox.queue
    sender = atomically nextOutgoing >>= \case
      Message m -> do
        case m of
          Rejected { reason } -> hub.options.logLine $ "refused " <> T.unpack hello.shard <> ": " <> T.unpack reason
          Welcome {} -> hub.options.logLine $ T.unpack hello.shard <> " (" <> peer <> ") joined"
          _ -> pure ()
        sendJSON conn m
        sender
      Hangup -> hangup conn
    receiver = forever $ receiveJSON conn >>= feed hub . Received ident
  flip finally leave $ do
    feed hub (Joined ident hello)
    withPingPong defaultPingPongOptions conn $ \_ -> race_ sender receiver

-- | One step of the state machine. The new state is only kept if its records
-- reached the disk; otherwise the shard gets no answer and tries again later.
feed :: Hub -> Input -> IO ()
feed hub input = do
  now <- getMonotonicTime
  modifyMVar_ hub.state $ \st -> do
    let (st', effects) = step hub.options.conf now input st
        records = [ r | Persist r <- effects ]
    appendLog hub.hubLog records
    forM_ records $ \case
      LogBreak { stored } -> do
        writeBreak hub.options.dataDir stored
        hub.options.logLine $ "BREAK " <> T.unpack stored.break'.handler <> ": "
          <> maybe "reason unknown" T.unpack stored.break'.reason <> " (" <> T.unpack stored.shard <> ")"
      LogMismatch { shard, report } ->
        hub.options.logLine $ "IMPORT MISMATCH on " <> T.unpack shard <> ": " <> T.unpack report.detail
      LogSequence { accepted } ->
        hub.options.logLine $ "sequence " <> show accepted.number <> " from " <> T.unpack accepted.origin
          <> ": " <> T.unpack accepted.handler <> ", " <> show (length accepted.txs) <> " calls"
      _ -> pure ()
    -- still under the lock, so that shards see messages in the order of the decisions
    forM_ effects $ \case
      Persist _ -> pure ()
      Send conn message -> push conn (Message message)
      Close conn -> push conn Hangup
    pure st'
  where
    push conn message = atomically $ do
      outboxes <- readTVar hub.outboxes
      forM_ (Map.lookup conn outboxes) $ \outbox -> do
        full <- isFullTBQueue outbox.queue
        if full then writeTVar outbox.overflown True else writeTBQueue outbox.queue message

statusLoop :: Hub -> IO ()
statusLoop hub = forever $ do
  void $ tryAny $ do
    now <- getMonotonicTime
    st <- readMVar hub.state
    let path = hub.options.dataDir </> "status.json"
    encodeFile (path <.> "tmp") (hubStatus now st)
    renameFile (path <.> "tmp") path
  threadDelay (round (hub.options.statusInterval * 1000000))

-- | One file per break with everything about it, and its calls in the corpus
-- format, to be replayed with Echidna.
writeBreak :: FilePath -> StoredBreak -> IO ()
writeBreak dir stored = do
  let name = T.unpack $ T.take 40 (T.map safe (T.takeWhile (/= '(') b.handler)) <> "-" <> T.take 16 b.breakId
      b = stored.break'
      safe c = if c `elem` ['a'..'z'] <> ['A'..'Z'] <> ['0'..'9'] <> "_" then c else '_'
      write path content = do
        exists <- doesFileExist path
        unless exists $ encodeFile (path <.> "tmp") content >> renameFile (path <.> "tmp") path
  write (dir </> "breaks" </> name <.> "json") (toJSON stored)
  write (dir </> "breaks" </> "reproducers" </> name <.> "txt") (toJSON b.txs)

-- | Comparison time does not depend on where the tokens differ.
sameToken :: Text -> Text -> Bool
sameToken a b = foldl' (.|.) 0 (zipWith xor (digest a) (digest b)) == 0
  where
    digest t = bytes (keccak' (encodeUtf8 t))
    bytes :: W256 -> [W256]
    bytes w = [ w `div` (256 ^ i) `mod` 256 | i <- [0 .. 31 :: Int] ]
