-- | WebSocket streams over TCP and TLS, for both sides.
module Echidna.Cluster.Transport
  ( HubAddress(..)
  , parseHubAddress
  , isLoopback
  , connectOptions
  , withHubConnection
  , ServerTls(..)
  , loadServerTls
  , ServerStream(..)
  , withServerStream
  , sendJSON
  , receiveJSON
  , hangup
  ) where

import Control.Exception (bracket, catch, throwIO, IOException, SomeException)
import Control.Monad (forever, unless, void, when)
import Data.Aeson (FromJSON, ToJSON, eitherDecode, encode)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.List (isPrefixOf)
import Data.Text (Text)
import Data.Text qualified as T
import Data.X509.CertificateStore (readCertificateStore)
import Network.Connection qualified as Conn
import Network.Socket (Socket)
import Network.Socket.ByteString qualified as Socket
import Network.TLS qualified as TLS
import Network.WebSockets qualified as WS
import Network.WebSockets.Stream (Stream, makeStream)
import Network.WebSockets.Stream qualified as Stream
import System.Timeout (timeout)
import System.X509 (getSystemCertificateStore)
import Text.Read (readMaybe)

import Echidna.Cluster.Protocol (maxMessageBytes)

data HubAddress = HubAddress
  { secure :: !Bool
  , host :: !String
  , port :: !Int
  } deriving (Eq, Show)

-- | Accepts @wss://host:port@ and @ws://host:port@, IPv6 hosts in brackets.
parseHubAddress :: Text -> Either String HubAddress
parseHubAddress url
  | Just rest <- T.stripPrefix "wss://" url = address True rest
  | Just rest <- T.stripPrefix "ws://" url = address False rest
  | otherwise = invalid
  where
    invalid = Left $ "cluster.hub must look like wss://host:port, not " <> show url
    address secure rest =
      let (hostPart, portPart) = T.breakOnEnd ":" (T.dropWhileEnd (== '/') rest)
          host = T.unpack $ T.dropAround (`elem` ("[]" :: String)) (T.dropEnd 1 hostPart)
      in case readMaybe (T.unpack portPart) of
        Just port | not (null host), '/' `notElem` host, port > 0, port < 65536 ->
          Right HubAddress { secure, host, port }
        _ -> invalid

isLoopback :: String -> Bool
isLoopback host = host `elem` ["localhost", "::1"] || "127." `isPrefixOf` host && all (`elem` ("0123456789." :: String)) host

connectOptions :: WS.ConnectionOptions
connectOptions = WS.defaultConnectionOptions
  { WS.connectionFramePayloadSizeLimit = WS.SizeLimit (fromIntegral maxMessageBytes)
  , WS.connectionMessageDataSizeLimit = WS.SizeLimit (fromIntegral maxMessageBytes)
  }

-- | Connect to the hub and run the action. With a CA file, only certificates
-- it signed are accepted.
withHubConnection :: HubAddress -> Maybe FilePath -> (WS.Connection -> IO a) -> IO a
withHubConnection address caFile action = do
  tlsSettings <- if not address.secure then pure Nothing else do
    store <- case caFile of
      Nothing -> getSystemCertificateStore
      Just path -> readCertificateStore path >>=
        maybe (throwIO $ userError $ "no certificate in cluster.caFile " <> path) pure
    let params = TLS.defaultParamsClient address.host ""
    pure $ Just $ Conn.TLSSettings params
      { TLS.clientShared = (TLS.clientShared params) { TLS.sharedCAStore = store }
      , TLS.clientSupported = TLS.defaultSupported
      }
  context <- Conn.initConnectionContext
  let params = Conn.ConnectionParams
        { Conn.connectionHostname = address.host
        , Conn.connectionPort = fromIntegral address.port
        , Conn.connectionUseSecure = tlsSettings
        , Conn.connectionUseSocks = Nothing
        }
  bracket (Conn.connectTo context params) (quietly . Conn.connectionClose) $ \conn -> do
    let receive = endOnEmpty <$> (Conn.connectionGetChunk conn `catch` \(_ :: IOException) -> pure "")
        send = maybe (pure ()) (Conn.connectionPut conn . LBS.toStrict)
    stream <- makeStream receive send
    WS.runClientWithStream stream address.host "/" connectOptions [] action

endOnEmpty :: ByteString -> Maybe ByteString
endOnEmpty chunk = if BS.null chunk then Nothing else Just chunk

quietly :: IO () -> IO ()
quietly io = io `catch` \(_ :: SomeException) -> pure ()

newtype ServerTls = ServerTls TLS.Credential

loadServerTls :: FilePath -> FilePath -> IO (Either String ServerTls)
loadServerTls certificate key = fmap ServerTls <$> TLS.credentialLoadX509 certificate key

data ServerStream = ServerStream
  { stream :: !Stream
  , trusted :: !(IORef Bool)
    -- ^ Until this is set, the peer may only send 'untrustedBytes' in total
  }

-- | Enough for a TLS-independent handshake and hello, far below 'maxMessageBytes'.
untrustedBytes :: Int
untrustedBytes = 64 * 1024

-- | Turn an accepted socket into a WebSocket stream.
withServerStream :: Maybe ServerTls -> Socket -> (ServerStream -> IO a) -> IO a
withServerStream tls socket action = case tls of
  Nothing -> run (Socket.recv socket 16384) (mapM_ (Socket.sendAll socket) . LBS.toChunks)
  Just (ServerTls credential) -> do
    context <- TLS.contextNew socket TLS.defaultParamsServer
      { TLS.serverShared = TLS.defaultShared { TLS.sharedCredentials = TLS.Credentials [credential] }
      , TLS.serverSupported = TLS.defaultSupported
      }
    TLS.handshake context
    r <- run (TLS.recvData context) (TLS.sendData context)
    quietly (TLS.bye context)
    pure r
  where
    run receiveChunk sendChunks = do
      trusted <- newIORef False
      received <- newIORef (0 :: Int)
      let receive = do
            chunk <- receiveChunk
            ok <- readIORef trusted
            unless ok $ do
              n <- atomicModifyIORef' received $ \n -> let n' = n + BS.length chunk in (n', n')
              when (n > untrustedBytes) $ throwIO $ userError "too much data before the hello"
            pure (endOnEmpty chunk)
      stream <- makeStream receive (maybe (pure ()) sendChunks)
      r <- action ServerStream { stream, trusted }
      quietly (Stream.close stream)
      pure r

sendJSON :: ToJSON a => WS.Connection -> a -> IO ()
sendJSON conn = WS.sendTextData conn . encode

-- | The next message; a malformed one ends the connection.
receiveJSON :: FromJSON a => WS.Connection -> IO a
receiveJSON conn = WS.receiveData conn >>=
  either (\e -> throwIO $ userError $ "malformed message: " <> e) pure . eitherDecode

-- | Say goodbye and give the peer a moment to read what was sent before.
hangup :: WS.Connection -> IO ()
hangup conn = quietly $ do
  WS.sendClose conn ("" :: LBS.ByteString)
  void $ timeout 2000000 $ forever $ void $ WS.receiveDataMessage conn
