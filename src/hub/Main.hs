module Main where

import Data.Version (showVersion)
import Options.Applicative
import Paths_echidna (version)
import System.Exit (die)
import System.IO (BufferMode(LineBuffering), hSetBuffering, stdout)
import System.Posix.Files (groupModes, otherModes, setFileCreationMask, unionFileModes)

import Echidna.Cluster.Hub.Server
import Echidna.Cluster.Hub.State (HubConf(..))
import Echidna.Cluster.Setup (loadToken)
import Echidna.Cluster.Transport (loadServerTls)

data Options = Options
  { optHost :: String
  , optPort :: Int
  , optDataDir :: FilePath
  , optTokenFile :: Maybe FilePath
  , optCert :: Maybe FilePath
  , optKey :: Maybe FilePath
  , optInsecure :: Bool
  , optAllowUnproven :: Bool
  , optReservationTimeout :: Double
  }

optionsParser :: Parser Options
optionsParser = Options
  <$> strOption (long "host" <> metavar "ADDRESS" <> value "127.0.0.1" <> showDefault
        <> help "Address to listen on")
  <*> option auto (long "port" <> metavar "PORT" <> value 7700 <> showDefault <> help "Port to listen on")
  <*> strOption (long "data-dir" <> metavar "DIR" <> value "echidna-hub" <> showDefault
        <> help "Directory for the log, the breaks and status.json")
  <*> optional (strOption (long "token-file" <> metavar "FILE"
        <> help "File with the token all shards share. Default: the environment variable ECHIDNA_CLUSTER_TOKEN"))
  <*> optional (strOption (long "cert" <> metavar "FILE" <> help "TLS certificate chain (PEM)"))
  <*> optional (strOption (long "key" <> metavar "FILE" <> help "TLS private key (PEM)"))
  <*> switch (long "insecure" <> help "Listen without TLS on an address that is not loopback")
  <*> switch (long "allow-unproven" <> help "Accept shards whose sequences carry no proof")
  <*> option auto (long "reservation-timeout" <> metavar "SECONDS" <> value 1800 <> showDefault
        <> help "How long a shard has to deliver a sequence it was asked for")

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  opts <- execParser $ info (helper <*> versionOption <*> optionsParser) $
    fullDesc <> progDesc "Shares coverage and breaks between Echidna processes" <> header "echidna-hub"
  -- the sequences are confidential
  _ <- setFileCreationMask (groupModes `unionFileModes` otherModes)
  token <- loadToken opts.optTokenFile >>= either die pure
  tls <- case (opts.optCert, opts.optKey) of
    (Just cert, Just key) -> loadServerTls cert key >>= either (die . ("cannot load the certificate: " <>)) (pure . Just)
    (Nothing, Nothing) -> pure Nothing
    _ -> die "--cert and --key go together"
  runHub (defaultHubOptions opts.optDataDir token)
    { host = opts.optHost, port = opts.optPort, tls, insecure = opts.optInsecure
    , conf = HubConf { reservationTimeout = opts.optReservationTimeout, allowUnproven = opts.optAllowUnproven }
    } $ \port ->
      putStrLn $ "listening on " <> maybe "ws" (const "wss") tls <> "://" <> opts.optHost <> ":" <> show port
  where
    versionOption = infoOption ("echidna-hub " <> showVersion version) (long "version" <> help "Show version")
