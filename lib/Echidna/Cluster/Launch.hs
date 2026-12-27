{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE RecordWildCards #-}

-- | Starts a whole cluster: one shard per config file, each on a host of its
-- own from a pool, and the hub on this host. The hosts reach the hub through
-- SSH tunnels opened from here, so nothing listens on a public address.
--
-- The suite is compiled once, here. The hosts get the same binary, the same
-- sources and the same compiler output, in a new directory per run.
module Echidna.Cluster.Launch where

import Control.Concurrent (myThreadId, threadDelay)
import Control.Exception (AsyncException(UserInterrupt), SomeException, bracket, onException, throwIO, throwTo)
import Control.Monad (filterM, forM, forM_, unless, void, when)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (dropWhileEnd, foldl', intercalate, isPrefixOf, nub, sort, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime, getCurrentTime, getZonedTime, parseTimeM)
import Data.Yaml qualified as Yaml
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Network.Socket qualified as Socket
import Options.Applicative
  (Parser, auto, eitherReader, help, internal, long, metavar, option, optional, showDefault, strOption, switch, value, (<|>))
import System.Directory
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.Process hiding (system)
import System.Random (randomRIO)
import System.Timeout (timeout)
import Text.Printf (printf)
import Text.Read (readMaybe)
import UnliftIO.Async (forConcurrently, mapConcurrently_, race_)
import UnliftIO.Exception (tryAny)
#ifndef mingw32_HOST_OS
import System.Posix.Signals (Handler(Catch), installHandler, sigHUP, sigTERM)
import System.Posix.Files (groupModes, otherModes, setFileCreationMask, unionFileModes)
#endif

import EVM.Solidity (BuildOutput(..), SourceCache(..))

import Echidna.Cluster.History (annotate, readHistory)
import Echidna.Cluster.Hub.Log (parseLog)
import Echidna.Cluster.Hub.Server
import Echidna.Cluster.Hub.State (HubConf(..), LogRecord, applyRecord, emptyHub, hubStatus)
import Echidna.Cluster.Launch.Scripts
import Echidna.Cluster.Setup (loadToken)
import Echidna.Solidity (compileContracts)
import Echidna.Solidity.Foundry (forgeOut, foundryOutArg, keepProjectFolders)
import Echidna.Types.Cluster (validShardName)
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Solidity (SolConf(..))

-- * Options

data LaunchOptions = LaunchOptions
  { configs :: FilePath
    -- ^ Prefix of the config files
  , pool :: FilePath
  , isolated :: Bool
    -- ^ Start the shards without a hub
  , dryRun :: Bool
  , allowLauncher :: Bool
    -- ^ Let this host be one of the shards' hosts
  , allowUnproven :: Bool
  , claimCmd :: Maybe FilePath
  , ssh :: FilePath
  , runsDir :: Maybe FilePath
  , startTimeout :: Int
  , rts :: Maybe String
  , pinned :: Bool
    -- ^ Never update this run
  }

launchOptionsParser :: Parser LaunchOptions
launchOptionsParser = LaunchOptions
  <$> strOption (long "cluster-configs" <> metavar "PREFIX"
        <> help "Start one shard for every YAML file with this prefix, each on a host of its own")
  <*> strOption (long "cluster-pool" <> metavar "FILE"
        <> help "Hosts to choose from, in order of preference: one per line, optionally followed by workers=, mem=, rts=, arenas= and dir=")
  <*> switch (long "cluster-isolated" <> help "Start the shards without connecting them")
  <*> switch (long "cluster-dry-run" <> help "Check the hosts and show the plan, but start nothing")
  <*> switch (long "cluster-allow-launcher" <> help "Allow a shard on this host, if it is in the pool")
  <*> switch (long "cluster-allow-unproven" <> help "Share sequences although this build cannot prove them")
  <*> optional (strOption (long "cluster-claim-cmd" <> metavar "COMMAND"
        <> help "Command to reserve hosts with, called as COMMAND claim|release HOST"))
  <*> strOption (long "cluster-ssh" <> metavar "COMMAND" <> value "ssh" <> showDefault
        <> help "Command used instead of ssh")
  <*> runsDirParser
  <*> option auto (long "cluster-start-timeout" <> metavar "SECONDS" <> value 900 <> showDefault
        <> help "How long to wait for all shards to join, deployment included")
  <*> optional (option (eitherReader validRts) (long "cluster-rts" <> metavar "OPTIONS"
        <> help "Options for the Haskell runtime of the shards, for example -M9G,-A16m"))
  <*> switch (long "cluster-pin" <> help "Keep this run on its build: --cluster-sync will refuse it")

runsDirParser :: Parser (Maybe FilePath)
runsDirParser = optional $ strOption (long "cluster-dir" <> metavar "DIR"
  <> help "Directory on this host for the files of the runs. Default: ~/echidna-runs")

data Control
  = Status (Maybe FilePath) String
  | Stop (Maybe FilePath) String
  | Serve FilePath

controlParser :: Parser Control
controlParser =
      flip Status <$> strOption (long "cluster-status" <> metavar "RUN" <> help "Show the state of a cluster") <*> runsDirParser
  <|> flip Stop <$> strOption (long "cluster-stop" <> metavar "RUN"
        <> help "Stop a cluster, collect its results and release its hosts") <*> runsDirParser
  <|> Serve <$> strOption (long "cluster-serve" <> metavar "DIR" <> internal)

control :: Control -> IO ExitCode
control = \case
  Status dir run -> withRun dir run showStatus
  Stop dir run -> unfinishedStart dir run >>= maybe (withRun dir run stopRun) releaseClaims
  Serve dir -> do
    restrictFiles
    readManifest dir >>= either failure (\m -> ExitSuccess <$ serve dir m)

-- * The run

-- | What status, stop and the hub need to know about a run. No secrets.
data Manifest = Manifest
  { run :: !String
  , generation :: !Int
    -- ^ Counts the builds of the suite in this run
  , commit :: !(Maybe Text)
    -- ^ Of the suite, if it is a git checkout
  , pinned :: !Bool
  , recipe :: !Recipe
  , ssh :: !FilePath
  , claimCmd :: !(Maybe FilePath)
  , isolated :: !Bool
  , allowUnproven :: !Bool
  , hubPort :: !Int
  , bundle :: !String
    -- ^ Digest of everything that was copied to the hosts
  , cryticArgs :: !(Maybe String)
    -- ^ In place of those in the config, see 'outDirectory'
  , shards :: ![Shard]
  } deriving (Show, Generic, ToJSON, FromJSON)

-- | The hosts of a run from the moment they are claimed, so that a start that
-- was cut off can be cleaned up. The manifest comes much later.
data Claims = Claims
  { run :: !String
  , ssh :: !FilePath
  , claimCmd :: !(Maybe FilePath)
  , hosts :: ![String]
  } deriving (Show, Generic, ToJSON, FromJSON)

claimsFile :: FilePath
claimsFile = "claims.json"

-- | What to release if this run never got as far as a manifest.
unfinishedStart :: Maybe FilePath -> String -> IO (Maybe (FilePath, Claims))
unfinishedStart dir run
  | not (plainName run) = pure Nothing
  | otherwise = do
      home <- (</> run) <$> runsRoot dir
      started <- doesFileExist (home </> "run.json")
      claimed <- doesFileExist (home </> claimsFile)
      if started || not claimed then pure Nothing else
        either (const Nothing) (Just . (home,)) <$> eitherDecodeFileStrict (home </> claimsFile)

releaseClaims :: (FilePath, Claims) -> IO ExitCode
releaseClaims (home, c) = do
  say $ c.run <> " never started, releasing its hosts"
  mapConcurrently_ (releaseHost c.ssh c.claimCmd c.run) c.hosts
  removeFile (home </> claimsFile)
  pure ExitSuccess

-- | A closed terminal or a kill ends the action like ctrl-c does, so that it
-- cleans up. Without this the process is gone at once.
endedBySignals :: IO a -> IO a
#ifdef mingw32_HOST_OS
endedBySignals = id
#else
endedBySignals action = do
  me <- myThreadId
  let install sig = (sig,) <$> installHandler sig (Catch (throwTo me UserInterrupt)) Nothing
      restore (sig, old) = installHandler sig old Nothing
  bracket (mapM install [sigHUP, sigTERM]) (mapM_ restore) (const action)
#endif

-- | How the run was started, to do it again with another build.
data Recipe = Recipe
  { suite :: !FilePath
  , file :: !FilePath
  , configs :: !FilePath
    -- ^ Prefix, seen from the suite
  , pool :: !FilePath
  , args :: ![String]
    -- ^ For the shards, without the file. The RPC URL is not in here.
  , allowLauncher :: !Bool
  , rts :: !(Maybe String)
  , startTimeout :: !Int
  } deriving (Show, Generic, ToJSON, FromJSON)

data Shard = Shard
  { name :: !Text
  , config :: !FilePath
  , host :: !String
  , dir :: !FilePath
    -- ^ On the host
  , unit :: !String
  , port :: !Int
    -- ^ End of the tunnel on the host, on loopback
  , slot :: !PoolHost
  } deriving (Show, Generic, ToJSON, FromJSON)

failure :: String -> IO ExitCode
failure message = ExitFailure 1 <$ hPutStrLn stderr ("cluster: " <> message)

say :: String -> IO ()
-- Goes on when nobody can read it any more, so that cleaning up does not stop here.
say message = void $ tryAny $ putStrLn ("cluster: " <> message) >> hFlush stdout

readManifest :: FilePath -> IO (Either String Manifest)
readManifest dir = do
  let path = dir </> "run.json"
  exists <- doesFileExist path
  if exists then eitherDecodeFileStrict path else pure (Left $ "no run at " <> dir)

runsRoot :: Maybe FilePath -> IO FilePath
runsRoot = maybe ((</> "echidna-runs") <$> getHomeDirectory) makeAbsolute

-- | Gives the directory of the current generation, and what is in its manifest.
withRun :: Maybe FilePath -> String -> (FilePath -> Manifest -> IO ExitCode) -> IO ExitCode
withRun dir run action
  | not (plainName run) = failure "invalid run name"
  | otherwise = do
      restrictFiles
      path <- (</> run) <$> runsRoot dir
      readManifest path >>= either failure (\m -> action (generationDir path m.generation) m)

-- | The first generation lives in the directory of the run itself.
generationDir :: FilePath -> Int -> FilePath
generationDir home n = if n == 1 then home else home </> ("g" <> show n)

-- | The directory of the run, from that of a generation.
runDir :: FilePath -> Manifest -> FilePath
runDir base m = if m.generation == 1 then base else takeDirectory base

-- | Make this generation the current one.
writeManifest :: FilePath -> Manifest -> IO ()
writeManifest home m = do
  let write dir = do
        encodeFile (dir </> "run.json.tmp") m
        renameFile (dir </> "run.json.tmp") (dir </> "run.json")
  mapM_ write (nub [generationDir home m.generation, home])

-- | Everything written here is only for this user: sources, corpus and token.
restrictFiles :: IO ()
#ifdef mingw32_HOST_OS
restrictFiles = pure ()
#else
restrictFiles = void $ setFileCreationMask (groupModes `unionFileModes` otherModes)
#endif

-- * Pool

data PoolHost = PoolHost
  { host :: String
  , workers :: Maybe Int
  , mem :: Maybe String
    -- ^ Memory cap as systemd takes it
  , rts :: Maybe String
    -- ^ Options for the Haskell runtime
  , arenas :: Maybe Int
    -- ^ In how many parts the C library may split its memory. Fewer waste less of
    -- it, but the workers wait for each other. Nothing: as many as it likes
  , dir :: FilePath
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

parsePool :: String -> Either String [PoolHost]
parsePool content = do
  hosts <- catMaybes <$> mapM parseLine (zip [1 :: Int ..] (lines content))
  case hosts of
    [] -> Left "the pool has no hosts"
    _ | twice@(_:_) <- duplicates [ h.host | h <- hosts ] -> Left $ "in the pool twice: " <> unwords twice
      | otherwise -> Right hosts
  where
  parseLine (n, line) = case words (takeWhile (/= '#') line) of
    [] -> Right Nothing
    host : columns -> either (Left . (("pool line " <> show n <> ": ") <>)) (Right . Just) $ do
      unless (validHost host) $ Left $ "invalid host name " <> show host
      foldr (\c acc -> acc >>= column c) (Right (PoolHost host Nothing Nothing Nothing Nothing "echidna-runs")) columns
  column c h = case break (== '=') c of
    ("workers", '=':v) | Just w <- readMaybe v, w > (0 :: Int) -> Right (h { workers = Just w } :: PoolHost)
    ("mem", '=':v) | validMem v -> Right h { mem = Just v }
    ("dir", '=':v) | plainPath v -> Right (PoolHost h.host h.workers h.mem h.rts h.arenas v)
    ("rts", '=':v) | Right r <- validRts v -> Right (PoolHost h.host h.workers h.mem (Just r) h.arenas h.dir)
    ("arenas", '=':v) | Just n <- readMaybe v, n > (0 :: Int) -> Right h { arenas = Just n }
    _ -> Left $ "invalid column " <> show c <> ", expected workers=N, mem=SIZE, rts=-OPTION,-OPTION, arenas=N or dir=PATH"
  validMem v = let (digits, suffix) = span isDigit v
               in not (null digits) && suffix `elem` ["", "K", "M", "G", "T", "%"]

-- | Options for the runtime, separated by commas.
validRts :: String -> Either String String
validRts v
  | not (null options'), all ok options' = Right (unwords options')
  | otherwise = Left "expected runtime options such as -M9G,-A16m"
  where
  options' = words (map (\c -> if c == ',' then ' ' else c) v)
  ok o = take 1 o == "-" && length o > 1 && o /= "-RTS" && all (\c -> isAlphaNum c || c `elem` ("-.=" :: String)) o

-- | The name goes to ssh as an argument, so it must not look like an option.
validHost :: String -> Bool
validHost h = not (null h) && take 1 h /= "-" && all (\c -> isAlphaNum c || c `elem` ("._-@:" :: String)) h

plainName :: String -> Bool
plainName n = not (null n) && take 1 n `notElem` ["-", "."] && all (\c -> isAlphaNum c || c `elem` ("._-" :: String)) n

-- | Paths of the launcher's own directories end up in sed and systemd
-- arguments, so only plain ones are used.
plainPath :: FilePath -> Bool
plainPath p = not (null p) && take 1 p /= "-" && ".." `notElem` splitDirectories p
  && all (\c -> isAlphaNum c || c `elem` ("._-/" :: String)) p

duplicates :: Ord a => [a] -> [a]
duplicates xs = [ x | (x, n) <- Map.toList (Map.fromListWith (+) [ (x, 1 :: Int) | x <- xs ]), n > 1 ]

-- * Checks

data Facts = Facts
  { machine :: String
    -- ^ Differs between machines, whatever their names
  , system :: String
  , cores :: Int
  , load :: Double
  , memTotal, memFree, disk :: Int
    -- ^ In KiB
  , lockedBy :: Maybe String
  , busyWith :: [String]
  , missingTools :: [String]
  } deriving (Eq, Show)

keyValues :: String -> [(String, String)]
keyValues out = [ (k, drop 1 v) | (k, v@('=':_)) <- map (break (== '=')) (lines out) ]

parseFacts :: String -> Maybe Facts
parseFacts out = do
  let kv = keyValues out
      get k = lookup k kv
      number k = get k >>= readMaybe
  _ <- get "done"
  machine <- get "machine"
  system <- get "system"
  cores <- number "cores"
  load <- number "load"
  memTotal <- number "memtotal"
  memFree <- number "memfree"
  disk <- number "disk"
  pure Facts { lockedBy = get "lock", busyWith = [ v | ("busy", v) <- kv ]
             , missingTools = [ v | ("missing", v) <- kv ], .. }

-- | Why a shard cannot run there, if so.
judge :: PoolHost -> Facts -> Maybe String
judge h f = listToMaybe $ concat
  [ [ "it is a " <> f.system <> " system" | f.system /= "Linux-x86_64" ]
  , [ "it lacks " <> unwords f.missingTools | not (null f.missingTools) ]
  , [ "locked by run " <> l <> " (end it with --cluster-stop)" | Just l <- [f.lockedBy] ]
  , [ "busy: runs " <> unwords f.busyWith | not (null f.busyWith) ]
  , [ printf "busy: load %.1f on %d cores" f.load f.cores | f.load > fromIntegral f.cores / 2 ]
  , [ printf "only %.1f of %.1f GB memory free, needs %.1f" (gb f.memFree) (gb f.memTotal) (gb needed) | f.memFree < needed ]
  , [ printf "only %.1f GB disk free, needs 5" (gb f.disk) | f.disk < 5 * 1024 * 1024 ]
  ]
  where
  gb x = fromIntegral x / (1024 * 1024) :: Double
  -- the cap if there is one, else half of the memory
  needed = case span isDigit <$> h.mem of
    Just (digits, suffix) | Just n <- readMaybe digits -> case suffix of
      "" -> n `div` 1024
      "K" -> n
      "M" -> n * 1024
      "G" -> n * 1024 * 1024
      "T" -> n * 1024 * 1024 * 1024
      _ -> f.memTotal * n `div` 200
    _ -> f.memTotal `div` 2

-- | All hosts at once; the reason or the facts for each.
checkHosts :: FilePath -> Bool -> [PoolHost] -> IO [(PoolHost, Either String Facts)]
checkHosts ssh allowLauncher hosts = do
  self <- (Just . dropWhileEnd isSpace <$> readFile "/proc/sys/kernel/random/boot_id") `orElseIO` Nothing
  pid <- getCurrentPid
  results <- forConcurrently hosts $ \h -> do
    r <- timeout 25000000 $ remote ssh h.host checkScript [h.dir, fromMaybe "" self, show pid] ""
    pure $ (h,) $ case r of
      Nothing -> Left "no answer within 25 seconds"
      Just (ExitSuccess, out, _) -> maybe (Left "the check gave no usable answer") Right (parseFacts out)
      Just (ExitFailure 255, _, err) -> Left $ "ssh not usable: " <> oneLine err
      Just (ExitFailure _, _, err) -> Left $ "the check failed: " <> oneLine err
  let verdict seen (h, Right f)
        | not allowLauncher, Just f.machine == self = (seen, (h, Left "it is this host (see --cluster-allow-launcher)"))
        | Just other <- Map.lookup f.machine seen = (seen, (h, Left $ "the same machine as " <> other))
        | Just why <- judge h f = (seen', (h, Left why))
        | otherwise = (seen', (h, Right f))
        where seen' = Map.insert f.machine h.host seen
      verdict seen r = (seen, r)
      go _ [] = []
      go seen (r:rs) = let (seen', r') = verdict seen r in r' : go seen' rs
  pure (go Map.empty results)

oneLine :: String -> String
oneLine = unwords . words . intercalate " " . filter (not . null) . lines

-- * SSH

-- | A key nobody has checked is refused, and the user's list of keys stays as
-- it is, whatever the ssh configuration says.
sshOptions :: [String]
sshOptions =
  [ "-o", "BatchMode=yes", "-o", "ConnectTimeout=10"
  , "-o", "ServerAliveInterval=15", "-o", "ServerAliveCountMax=4"
  , "-o", "StrictHostKeyChecking=yes", "-o", "UpdateHostKeys=no" ]

remoteCommand :: FilePath -> String -> String -> [String] -> CreateProcess
remoteCommand ssh host script args =
  proc ssh $ sshOptions <> ["-T", "--", host, unwords ("sh" : "-c" : map shellQuote (script : "sh" : args))]

-- | Run a script on a host. The input may be secret, the arguments may not.
remote :: FilePath -> String -> String -> [String] -> String -> IO (ExitCode, String, String)
remote ssh host script args input = readCreateProcessWithExitCode (remoteCommand ssh host script args) input

local :: String -> [String] -> IO (ExitCode, String, String)
local script args = readCreateProcessWithExitCode (proc "sh" ("-c" : script : "sh" : args)) ""

orThrow :: String -> IO (ExitCode, String, String) -> IO String
orThrow what action = action >>= \case
  (ExitSuccess, out, _) -> pure out
  (_, _, err) -> ioError $ userError $ what <> ": " <> oneLine err

-- * Command line of the shards

-- | Options of the launcher and those it sets itself, taken out of the command
-- line; everything else goes to the shards as it is.
passThrough :: [String] -> [FilePath] -> [String]
passThrough args files = go (filter (`notElem` files) args)
  where
  go [] = []
  go (a:rest)
    | a `elem` flags = go rest
    | a `elem` valued = go (drop 1 rest)
    | any (\v -> (v <> "=") `isPrefixOf` a) valued = go rest
    | otherwise = a : go rest
  flags = [ "--cluster-isolated", "--cluster-dry-run", "--cluster-allow-launcher", "--cluster-allow-unproven", "--cluster-pin", "--reuse-build" ]
  valued = [ "--cluster-configs", "--cluster-pool", "--cluster-claim-cmd", "--cluster-ssh", "--cluster-dir"
           , "--cluster-start-timeout", "--cluster-rts", "--rpc-url" ]

hasOption :: String -> [String] -> Bool
hasOption name = any (\a -> a == name || (name <> "=") `isPrefixOf` a)

dropOption :: String -> [String] -> [String]
dropOption name = go
  where
  go [] = []
  go (a:rest) | a == name = go (drop 1 rest)
              | (name <> "=") `isPrefixOf` a = go rest
              | otherwise = a : go rest

-- | Settings that come from the environment, as they may be secret.
forwardedVariables :: [String]
forwardedVariables =
  [ "ECHIDNA_RPC_URL", "ECHIDNA_RPC_FALLBACK_URL", "ECHIDNA_RPC_FALLBACK_URLS", "ECHIDNA_RPC_BLOCK", "ETHERSCAN_API_KEY" ]

-- | The part of the file name after the prefix, if it can be a name.
shardNameFor :: FilePath -> FilePath -> Text
shardNameFor prefix file = T.pack $ if null rest then base else rest
  where
  base = map safe (takeBaseName file)
  rest = dropWhile (`elem` ("-_." :: String)) $ fromMaybe base (stripPrefix (map safe (takeFileName prefix)) base)
  safe c = if isAlphaNum c || c `elem` ("._-" :: String) then c else '_'

-- * Launch

-- | Start a cluster. Gets the raw command line, the given files, the RPC URL
-- of the command line, and a way to load a config with that command line.
launch :: LaunchOptions -> [String] -> [FilePath] -> Maybe Text -> (FilePath -> IO EConfig) -> IO ExitCode
launch opts args files rpcUrl loadConfig = do
  restrictFiles
  planned <- plan opts args files loadConfig
  case planned of
    Left why -> failure why
    Right (file, configs, hosts) -> do
      checked <- checkHosts opts.ssh opts.allowLauncher hosts
      let good = [ h | (h, Right _) <- checked ]
          n = length configs
      forM_ checked $ \(h, r) -> either (\why -> say $ h.host <> ": rejected, " <> why) (const $ pure ()) r
      forM_ (zip configs good) $ \((path, _, _), h) -> say $ path <> " -> " <> h.host
      if | length good < n -> failure $ show n <> " config files need " <> show n <> " hosts, but only "
             <> show (length good) <> " of " <> show (length hosts) <> " can be used. Nothing was started."
         | opts.dryRun -> ExitSuccess <$ say "dry run, nothing was started"
         | otherwise -> do
             result <- tryAny $ endedBySignals $ start opts args file configs good rpcUrl
             either (\e -> failure $ oneLine (show e)) pure result

type PlannedConfig = (FilePath, Text, EConfig)

plan :: LaunchOptions -> [String] -> [FilePath] -> (FilePath -> IO EConfig) -> IO (Either String (FilePath, [PlannedConfig], [PoolHost]))
plan opts args files loadConfig = do
  here <- getCurrentDirectory
  let folder = takeDirectory opts.configs
      isConfig f = takeFileName opts.configs `isPrefixOf` f && takeExtension f `elem` [".yaml", ".yml"]
  folderExists <- doesDirectoryExist folder
  found <- if folderExists then sort . filter isConfig <$> listDirectory folder else pure []
  paths <- filterM doesFileExist [ normalise (folder </> f) | f <- found ]
  pooled <- tryAny (readFile opts.pool >>= \s -> length s `seq` pure s)
  let names = map (shardNameFor opts.configs) paths
      inside p = isRelative p && ".." `notElem` splitDirectories p
      relative = makeRelative here
  if | hasOption "--config" args -> pure $ Left "--config and --cluster-configs exclude each other"
     | null paths -> pure $ Left $ "no YAML file starts with " <> opts.configs
     | twice@(_:_) <- duplicates names -> pure $ Left $ "config files with the same shard name: " <> T.unpack (T.unwords twice)
     | bad:_ <- filter (not . validShardName) names -> pure $ Left $ "no valid shard name: " <> T.unpack bad
     | not (all (inside . relative) paths) -> pure $ Left "the config files must be in the current directory or below"
     | [file] <- files, inside (relative file) -> case pooled of
         Left e -> pure $ Left $ "cannot read the pool: " <> oneLine (show e)
         Right content -> case parsePool content of
           Left why -> pure $ Left why
           Right hosts -> do
             loaded <- mapM loadConfig paths
             let settings c = (c.solConf.cryticArgs, c.solConf.solcArgs, c.solConf.solcLibs)
             pure $ if length (nub (map settings loaded)) > 1
               then Left "the config files compile differently (cryticArgs, solcArgs, solcLibs), but the suite is compiled once for all"
               else Right (relative file, zip3 (map relative paths) names loaded, hosts)
     | otherwise -> pure $ Left "a cluster needs exactly one file or project, in the current directory or below"

start :: LaunchOptions -> [String] -> FilePath -> [PlannedConfig] -> [PoolHost] -> Maybe Text -> IO ExitCode
start opts args file configs candidates rpcUrl = do
  suite <- getCurrentDirectory
  root <- runsRoot opts.runsDir
  stamp <- formatTime defaultTimeLocale "%Y%m%d-%H%M%S" <$> getZonedTime
  salt <- randomRIO (0x1000, 0xffff :: Int)
  let label = takeWhile isAlphaNum (takeFileName opts.configs)
      run = (if null label then "run" else label) <> "-" <> stamp <> "-" <> printf "%x" salt
      home = root </> run
  unless (plainPath home) $ ioError $ userError $ "the directory for runs has special characters: " <> home
  when ((addTrailingPathSeparator suite) `isPrefixOf` home) $ ioError $ userError
    "the directory for runs is inside the suite, use --cluster-dir"
  claimCmd <- traverse (\c -> if '/' `elem` c then makeAbsolute c else pure c) opts.claimCmd
  ssh <- if '/' `elem` opts.ssh then makeAbsolute opts.ssh else pure opts.ssh
  prefix <- makeAbsolute opts.configs
  pool <- makeAbsolute opts.pool
  commit <- commitOf suite
  createDirectoryIfMissing True root
  createDirectory home
  say $ "run " <> run
  hosts <- claimHosts ssh claimCmd run (length configs) candidates
  planned <- newIORef []
  let giveUp = do
        say "the start failed, cleaning up"
        shards <- readIORef planned
        forM_ shards $ \s -> void $ tryAny $ remote ssh s.host stopScript [s.dir, s.unit, run] ""
        void $ tryAny $ local stopScript [home, hubUnit run 1, run]
        mapConcurrently_ (releaseHost ssh claimCmd run . (.host)) hosts
        -- another run may have them from now on
        void $ tryAny $ removeFile (home </> claimsFile)
  manifest <- flip onException giveUp $ do
    encodeFile (home </> claimsFile) Claims { run, ssh, claimCmd, hosts = map (.host) hosts }
    (bundle, _, cryticArgs) <- prepare suite home file configs
    hubPort <- freePort
    ports <- distinctPorts (length hosts) hubPort
    let wantedDirs = [ h.dir </> (run <> "-" <> T.unpack name) | (h, (_, name, _)) <- zip hosts configs ]
    say $ "copying to " <> show (length hosts) <> " hosts"
    dirs <- onAll (zip hosts wantedDirs) $ \(h, dir) -> copyTo ssh home bundle h.host dir
    let shards = [ Shard { name, config, host = h.host, dir, unit = "echidna-" <> run <> "-" <> T.unpack name, port, slot = h }
                 | (h, (config, name, _), dir, port) <- zip4' hosts configs dirs ports ]
        recipe = Recipe { suite, file, configs = makeRelative suite prefix, pool, args = passThrough args [file]
                        , allowLauncher = opts.allowLauncher, rts = opts.rts, startTimeout = opts.startTimeout }
        manifest = Manifest { run, generation = 1, commit, pinned = opts.pinned, recipe, ssh, claimCmd
                            , isolated = opts.isolated, allowUnproven = opts.allowUnproven, hubPort, bundle, cryticArgs, shards }
    writeIORef planned shards
    writeManifest home manifest
    token <- newToken
    writeFile (home </> "token") (token <> "\n")
    unless opts.isolated $ startHub home manifest
    environment <- shardEnvironment
    -- for the shards of a later generation; a stop removes it
    unless opts.isolated $ writeFile (home </> "env") environment
    _ <- onAll shards $ startShard home manifest environment token
    pure manifest
  say $ "started, waiting for the shards (status: --cluster-status " <> run <> ")"
  awaitShards home manifest
  where
  zip4' (a:as) (b:bs) (c:cs) (d:ds) = (a, b, c, d) : zip4' as bs cs ds
  zip4' _ _ _ _ = []
  shardEnvironment = do
    fromEnv <- forM forwardedVariables $ \v -> fmap (v,) <$> lookupEnv v
    let given = Map.fromList (catMaybes fromEnv)
        settings = maybe given (\u -> Map.insert "ECHIDNA_RPC_URL" (T.unpack u) given) rpcUrl
    pure $ unlines [ k <> "=" <> shellQuote v | (k, v) <- Map.toList settings ]

-- | Hosts in order of preference until there are enough. A host that cannot be
-- claimed is skipped; if there are too few, all are released again.
claimHosts :: FilePath -> Maybe FilePath -> String -> Int -> [PoolHost] -> IO [PoolHost]
claimHosts ssh claimCmd run wanted = go []
  where
  go claimed _ | length claimed == wanted = pure (reverse claimed)
  go claimed [] = do
    mapConcurrently_ (releaseHost ssh claimCmd run . (.host)) claimed
    ioError $ userError $ "only " <> show (length claimed) <> " of " <> show wanted <> " hosts could be claimed. Nothing was started."
  go claimed (h:rest) = do
    r <- claim h `onException` mapConcurrently_ (releaseHost ssh claimCmd run . (.host)) claimed
    case r of
      Right () -> go (h : claimed) rest
      Left why -> say (h.host <> ": cannot be claimed, " <> why) >> go claimed rest
  claim h = runClaim claimCmd "claim" h.host >>= \case
    Left why -> pure (Left why)
    Right () -> flip onException (releaseHost ssh claimCmd run h.host) $ do
      r <- tryAny $ remote ssh h.host lockScript [run] ""
      case r of
        Right (ExitSuccess, _, _) -> pure (Right ())
        other -> do
          _ <- runClaim claimCmd "release" h.host
          pure $ Left $ either (\e -> oneLine (show e)) (\(_, _, err) -> oneLine err) other

runClaim :: Maybe FilePath -> String -> String -> IO (Either String ())
runClaim Nothing _ _ = pure (Right ())
runClaim (Just cmd) verb host = tryAny (readCreateProcessWithExitCode (proc cmd [verb, host]) "") >>= \case
  Left e -> pure $ Left $ oneLine (show e)
  Right (ExitSuccess, _, _) -> pure (Right ())
  Right (_, out, err) -> pure $ Left $ "the claim command says: " <> oneLine (err <> " " <> out)

-- | Unlock and release; complains, but goes on, when that fails.
releaseHost :: FilePath -> Maybe FilePath -> String -> String -> IO ()
releaseHost ssh claimCmd run host = do
  r <- tryAny $ remote ssh host unlockScript [run] ""
  case r of
    Right (ExitSuccess, _, _) -> pure ()
    Right (_, _, err) -> say $ host <> ": cannot unlock, " <> oneLine err
    Left e -> say $ host <> ": cannot unlock, " <> oneLine (show e)
  runClaim claimCmd "release" host >>= either (\why -> say $ host <> ": cannot be released, " <> why) pure

-- | Copy the suite, compile it there, and pack it with the binary. Returns the
-- digest of the bundle, and the arguments for crytic-compile if the hosts need
-- others than those in the config.
prepare :: FilePath -> FilePath -> FilePath -> [PlannedConfig] -> IO (String, BuildOutput, Maybe String)
prepare suite home file configs = do
  let bundle = home </> "bundle"
  exe <- getExecutablePath
  say "copying the suite and compiling it once"
  links <- orThrow "cannot copy the suite" $ local collectScript [suite, bundle, exe]
  forM_ (lines links) $ \l -> say $ "warning: this link leads out of the suite and may be broken on the hosts: " <> l
  _ <- orThrow "the copied Echidna does not run" $ local "\"$1/bin/echidna\" --version" [bundle]
  let (_, _, cfg) = case configs of { c:_ -> c; [] -> error "no config files" }
  cryticArgs <- outDirectory home file (map (\(_, _, c) -> c) configs)
  output <-
    bracket getCurrentDirectory setCurrentDirectory $ \_ -> do
      setCurrentDirectory (bundle </> "suite")
      -- the build the hosts will use, not an old one in the default directory
      let args = maybe cfg.solConf.cryticArgs words cryticArgs
      output <- compileContracts (cfg.solConf { cryticArgs = args } :: SolConf) (pure file)
      -- the hosts have no forge that could tell, but the workers need the folders
      keepProjectFolders file
      checkSources (bundle </> "suite") [ path | (path, _) <- Map.elems output.sources.files ]
      pure output
  digest <- dropWhileEnd isSpace <$> orThrow "cannot pack the suite" (local sealScript [bundle, home </> "bundle.tar.gz"])
  pure (digest, output, cryticArgs)

-- | Every source file that the build names is read again on the hosts, so it
-- has to be in the copy. The list is checked there as well.
checkSources :: FilePath -> [FilePath] -> IO ()
checkSources suite paths = do
  here <- canonicalizePath suite
  let relative p = if isRelative p then normalise p else makeRelative here (normalise p)
      inside = nub (sort (map relative paths))
  missing <- filterM (\p -> not <$> if isRelative p then doesFileExist (here </> p) else pure False) inside
  case missing of
    [] -> writeFile (takeDirectory suite </> "SOURCES") (unlines inside)
    p:_ -> ioError $ userError $ "the build uses " <> show (length missing)
      <> " source files that are not in the suite's directory, for example " <> p

-- | Foundry's out directory, when it is not the default one: the hosts have no
-- forge that could tell.
outDirectory :: FilePath -> FilePath -> [EConfig] -> IO (Maybe String)
outDirectory home file configs = do
  let project = home </> "bundle" </> "suite" </> file
      args = concat [ c.solConf.cryticArgs | c <- take 1 configs ]
  isFoundry <- doesFileExist (project </> "foundry.toml")
  if not isFoundry || isJust (foundryOutArg args) then pure Nothing else do
    out <- forgeOut project
    pure $ if normalise out == "out" then Nothing
           else Just $ unwords (args <> ["--foundry-out-directory", out])

copyTo :: FilePath -> FilePath -> String -> String -> FilePath -> IO FilePath
copyTo ssh home bundle host dir = withBinaryFile (home </> "bundle.tar.gz") ReadMode $ \archive -> do
  let command = remoteCommand ssh host unpackScript [dir, bundle, home </> "bundle" </> "suite"]
  (code, out, err) <- withCreateProcess command { std_in = UseHandle archive, std_out = CreatePipe, std_err = CreatePipe } $
    \_ hOut hErr process -> case (hOut, hErr) of
      (Just o, Just e) -> do
        [out, err] <- forConcurrently [o, e] $ \h -> hGetContents h >>= \s -> length s `seq` pure s
        code <- waitForProcess process
        pure (code, out, err)
      _ -> ioError (userError "no pipes")
  case (code, reverse (lines out)) of
    (ExitSuccess, final:_) | isAbsolute final -> pure final
    _ -> ioError $ userError $ host <> ": the copy failed: " <> oneLine err

hubUnit :: String -> Int -> String
hubUnit run n = "echidna-" <> run <> (if n == 1 then "" else "-g" <> show n) <> "-hub"

-- | The commit of a checkout, marked if it has changes on top.
commitOf :: FilePath -> IO (Maybe Text)
commitOf suite = do
  r <- local commitScript [suite] `orElseIO` (ExitFailure 1, "", "")
  pure $ case r of
    (ExitSuccess, out, _) | [commit] <- lines out -> Just (T.pack commit)
    _ -> Nothing

-- | Start the hub and the tunnels as a service of their own on this host.
startHub :: FilePath -> Manifest -> IO ()
startHub home m = do
  writeFile (home </> "run.sh") $ unlines
    [ "cd \"$(dirname \"$0\")\" || exit 1"
    , "umask 077; echo $$ > pid"
    , "bundle/bin/echidna --cluster-serve " <> shellQuote home <> " >> log 2>&1 </dev/null &"
    , "p=$!; trap 'kill -INT $p' INT TERM HUP"
    , "wait $p; c=$?"
    , "while kill -0 $p 2>/dev/null; do wait $p; c=$?; done"
    , "exit $c" ]
  writeFile (home </> "run-id") (m.run <> "\n")
  _ <- orThrow "cannot start the hub" $ local
    (unlines ["set -e; umask 077; cd \"$1\"", detach "\"$1\"" "\"$2\"" "50%" "-p Restart=on-failure -p RestartSec=2"])
    [home, hubUnit m.run m.generation]
  up <- waitUntil 30 $ doesFileExist (home </> "hub" </> "status.json")
  unless up $ do
    end <- readFile (home </> "log") `orElseIO` ""
    ioError $ userError $ "the hub does not start: " <> oneLine end

-- | Arguments for Echidna in the copied suite, from which it runs.
shardCommand :: Manifest -> FilePath -> PoolHost -> FilePath -> [String]
shardCommand m config h section = concat
  [ [m.recipe.file, "--reuse-build", "--config", config, "--cluster-section", section]
  , [ "--disable-slither" | "--disable-slither" `notElem` rest ]
  , if hasOption "--format" rest then [] else ["--format", "text"]
  , maybe [] (\w -> ["--workers", show w]) h.workers
  , maybe [] (\a -> ["--crytic-args", a]) m.cryticArgs
  , maybe [] (\r -> ["+RTS"] <> words r <> ["-RTS"]) (h.rts <|> m.recipe.rts)
  , rest ]
  where
  rest = maybe id (const $ dropOption "--workers") h.workers $
         maybe id (const $ dropOption "--crytic-args") m.cryticArgs m.recipe.args

-- | Start a shard from its copy. The first directory is that of the generation.
startShard :: FilePath -> Manifest -> String -> String -> Shard -> IO ()
startShard base m environment token s = do
  section <- clusterSection
  void $ orThrow (s.host <> ": cannot start the shard") $
    remote m.ssh s.host startScript
      [s.dir, s.unit, fromMaybe "90%" s.slot.mem, shardScript (shardCommand m s.config s.slot "../section.json"), LBS.unpack (encode section), m.run]
      (token <> "\n" <> environment <> foldMap (\n -> "MALLOC_ARENA_MAX=" <> show n <> "\n") s.slot.arenas)
  where
  -- what the config file says about the cluster, with the connection filled in
  clusterSection = do
    parsed <- Yaml.decodeFileEither (base </> "bundle" </> "suite" </> s.config)
    let own = case parsed of
          Right (Object o) | Just (Object c) <- KeyMap.lookup "cluster" o -> c
          _ -> mempty
        connection | m.isolated = [("isolated", Bool True)]
                   | otherwise = [("hub", String $ "ws://127.0.0.1:" <> T.pack (show s.port)), ("tokenFile", "../token")]
        filled = KeyMap.fromList $ connection
          <> [("shard", String s.name), ("stateDir", "../state")]
          <> [ (Key.fromString "allowUnproven", Bool True) | m.allowUnproven ]
    pure $ Object (KeyMap.union filled own)

-- | Wait until every shard has joined (or, without a hub, is fuzzing).
awaitShards :: FilePath -> Manifest -> IO ExitCode
awaitShards home m = do
  begin <- getMonotonicTime
  let
    go joined = do
      probes <- forConcurrently m.shards $ \s -> (s,) <$> probe m s
      hub <- hubShards home
      let isIn (s, p) = if m.isolated then not (null p.statusLines) && p.running
                                      else maybe False (.connected) (Map.lookup s.name hub)
          joined' = joined <> Set.fromList [ s.name | (s, p) <- probes, isIn (s, p) ]
          missing = [ (s, p) | (s, p) <- probes, s.name `Set.notMember` joined' || p.dead ]
          hopeless = not (null missing) && all ((.dead) . snd) missing
      forM_ [ s | (s, _) <- probes, s.name `Set.member` joined', s.name `Set.notMember` joined ] $ \s ->
        say $ s.host <> ": " <> T.unpack s.name <> (if m.isolated then " is fuzzing" else " joined")
      now <- getMonotonicTime
      if | null missing -> ExitSuccess <$ say ("all " <> show (length m.shards) <> " shards are up")
         | hopeless || now - begin > fromIntegral m.recipe.startTimeout -> do
             forM_ missing $ \(s, p) -> do
               end <- remote m.ssh s.host tailScript [s.dir] "" `orElseIO` (ExitFailure 1, "", "")
               hPutStrLn stderr $ "cluster: " <> s.host <> ": " <> T.unpack s.name <> " is missing, " <> p.condition
                 <> ". End of its log:\n" <> (let (_, out, _) = end in out)
             failure $ show (length missing) <> " of " <> show (length m.shards)
               <> " shards are missing. The others keep running; stop them with --cluster-stop " <> m.run
         | otherwise -> threadDelay 3000000 >> go joined'
  go mempty

-- * Status and stop

data Probe = Probe
  { running, dead :: Bool
  , condition :: String
  , statusLines :: [String]
  }

probe :: Manifest -> Shard -> IO Probe
probe m s = do
  r <- timeout 25000000 (remote m.ssh s.host probeScript [s.dir, s.unit] "") `orElseIO` Nothing
  pure $ case r of
    Just (ExitSuccess, out, _) ->
      let kv = keyValues out
          running = isJust (lookup "alive" kv)
      in Probe { running, dead = not running, statusLines = [ v | ("status", v) <- kv ]
               , condition = if running then "running" else case lookup "exit" kv of
                   Just c -> "ended with code " <> c
                   Nothing -> "not running" }
    Just (_, _, err) -> Probe False False ("unreachable: " <> oneLine err) []
    Nothing -> Probe False False "unreachable" []

-- | The workers of a shard that ended with an error, from the end of its status line.
deadIn :: Probe -> Maybe String
deadIn p = after "DEAD WORKERS: " =<< listToMaybe (reverse p.statusLines)

data HubShard = HubShard
  { connected :: Bool
  , contact :: Maybe Int
  , sent, mismatches :: Int
  , received :: Maybe Int
  , engine :: Maybe String
  }

instance FromJSON HubShard where
  parseJSON = withObject "shard" $ \o -> do
    stats <- o .:? "stats" .!= Null
    let stat path = case stats of { Object s -> path s; _ -> pure Nothing }
    HubShard <$> o .: "connected" <*> o .:? "seconds_since_contact"
      <*> o .: "sequences" <*> o .: "import_mismatches"
      <*> stat (\s -> s .: "counters" >>= fmap Just . (.: "importsReplayed"))
      <*> stat (.:? "engine")

hubShards :: FilePath -> IO (Map Text HubShard)
hubShards home = fromMaybe mempty . field "shards" <$> hubSummary home

hubSummary :: FilePath -> IO Value
hubSummary home = either (const Null) id <$> eitherDecodeFileStrict (home </> "hub" </> "status.json") `orElseIO` Right Null

field :: FromJSON a => Key.Key -> Value -> Maybe a
field name = \case
  Object o | Just v <- KeyMap.lookup name o, Success x <- fromJSON v -> Just x
  _ -> Nothing

-- | The breaks of the run: from the hub, or put together from what the
-- isolated shards stored, with the code and the grouping of the hub.
breaksOfRun :: FilePath -> Manifest -> IO Value
breaksOfRun home m = do
  history <- readHistory (historyFile (runDir home m)) >>= either (\e -> [] <$ hPutStrLn stderr ("cluster: cannot read the history: " <> e)) pure
  annotate history <$> stored
  where
  stored
    | not m.isolated = hubSummary home
    | otherwise = hubStatus 0 . foldl' (flip applyRecord) (emptyHub "") <$> recordsOfRun home m (const True)

-- | What the hub, or without one each shard, wrote down, from the lines of the
-- logs that are wanted. The log of a long run is large.
recordsOfRun :: FilePath -> Manifest -> (BS.ByteString -> Bool) -> IO [LogRecord]
recordsOfRun home m wanted
  | not m.isolated = BS.readFile (home </> "hub" </> "hub.log") >>= parsed "the hub"
  | otherwise = fmap concat $ forConcurrently m.shards $ \s -> do
      let collected = home </> "results" </> T.unpack s.name </> "state" </> "hub.log"
      exists <- doesFileExist collected
      (if exists then BS.readFile collected else fetch s `orElseIO` "") >>= parsed s.host
  where
  parsed whose content = case parseLog (BSC.unlines (filter wanted (complete content))) of
    Right (records, _) -> pure records
    Left why -> [] <$ hPutStrLn stderr ("cluster: " <> whose <> ": cannot read its breaks, " <> why)
  -- the last line may still be in the writing
  complete = BSC.lines . fst . BS.breakEnd (== 0x0a)
  fetch s = withCreateProcess (remoteCommand m.ssh s.host breakLogScript [s.dir]) { std_out = CreatePipe } $ \_ out _ p ->
    maybe (pure "") BS.hGetContents out <* waitForProcess p

historyFile :: FilePath -> FilePath
historyFile home = home </> "history.jsonl"

-- | The number of breaks is the number of groups, whatever became of them.
showBreaks :: Value -> [String]
showBreaks summary =
  ("breaks: " <> show (length groups) <> states <> (if null unknown then "" else
    ", and " <> show (length unknown) <> " with unknown reason, which may be the same as others")) :
  concatMap block (groups <> unknown)
  where
  groups = fromMaybe [] (field "breaks" summary) :: [Value]
  unknown = fromMaybe [] (field "breaks_with_unknown_reason" summary) :: [Value]
  text name g = maybe "?" T.unpack (field name g)
  state g = fromMaybe "open" (T.unpack <$> field "state" g)
  counted = Map.fromListWith (+) [ (state g, 1 :: Int) | g <- groups ]
  states = if all (== "open") (Map.keys counted) then "" else
    " (" <> intercalate ", " [ show n <> " " <> name | (name, n) <- Map.toList counted ] <> ")"
  calls name g = (field name g >>= field "calls") :: Maybe Int
  block g = line g : history g <> [ "      note by " <> text "by" n <> ": " <> oneLine (text "note" n) | n <- fromMaybe [] (field "notes" g) :: [Value] ]
  line g = "  " <> text "group" g <> "  " <> text "handler" g <> ": " <> oneLine (text "reason" g)
    <> "  (" <> show (fromMaybe 0 (field "hits" g) :: Int) <> " hits on " <> unwords (maybe [] (map T.unpack) (field "found_by" g))
    <> maybe "" ((", first by a " <>) . T.unpack) (field "first_how" g)
    <> maybe "" (\n -> ", " <> show n <> " calls") (calls "shortest" g)
    <> maybe "" (\n -> ", minimized " <> show n) (calls "minimized" g) <> ")"
  -- only what is not plain
  history g = [ "      FAILED AGAIN after it was gone" | field "failed_again" g == Just True ] <>
    [ "      " <> text "state" e <> " on " <> take 12 (text "commit" e) <> ": " <> oneLine (text "detail" e)
        <> maybe "" ((", see " <>) . T.unpack) (field "linked" e)
    | e <- take 1 (reverse (fromMaybe [] (field "history" g))) :: [Value]
    , text "state" e /= "open" || isJust (field "linked" e :: Maybe Text) || "not checked" `isPrefixOf` text "detail" e ]

-- | Calls per second over the given status lines of a log.
callRate :: [String] -> Maybe Double
callRate ls = case mapMaybe sample ls of
  first:rest | (t1, c1) <- foldl (\_ x -> x) first rest, (t0, c0) <- first, t1 > t0 ->
    Just $ fromIntegral (c1 - c0) / realToFrac (diffUTCTime t1 t0)
  _ -> Nothing
  where
  sample l = do
    time <- parseTimeM True defaultTimeLocale "%Y-%m-%d %H:%M:%S%Q" (takeWhile (/= ']') (drop 1 l)) :: Maybe UTCTime
    calls <- readMaybe . takeWhile isDigit =<< after "fuzzing: " l
    pure (time, calls :: Int)

after :: String -> String -> Maybe String
after key l = listToMaybe [ rest | i <- [0 .. length l - 1], Just rest <- [stripPrefix key (drop i l)] ]

showStatus :: FilePath -> Manifest -> IO ExitCode
showStatus home m = do
  (text, fine) <- describeStatus home m
  mapM_ putStrLn text
  pure $ if fine then ExitSuccess else ExitFailure 1

-- | The state of a run as text, and whether it is as it should be.
describeStatus :: FilePath -> Manifest -> IO ([String], Bool)
describeStatus home m = do
  probes <- forConcurrently m.shards $ \s -> (s,) <$> probe m s
  hub <- hubShards home
  summary <- breaksOfRun home m
  hubProbe <- if m.isolated then pure Nothing else fmap (\(_, out, _) -> out) . Just <$> local probeScript [home, hubUnit m.run m.generation]
  stopped <- doesFileExist (home </> "stopped")
  let title = "run " <> m.run <> (if stopped then " (stopped)" else "") <> (if m.isolated then ", isolated" else "")
        <> (if m.generation == 1 then "" else ", generation " <> show m.generation)
        <> maybe "" ((", commit " <>) . T.unpack) m.commit <> (if m.pinned then ", pinned" else "")
        <> (if m.isolated then "" else ", hub " <> (if maybe False (isJust . lookup "alive" . keyValues) hubProbe then "running" else "NOT RUNNING"))
  let shown = maybe "-" show
      table = ["HOST", "CONFIG", "STATE", "ENGINE", "CALLS/S", "COVERAGE", "SENT", "RECEIVED", "MISMATCHES", "BREAKS", "LAST CONTACT"] :
        [ [ s.host, s.config, p.condition <> maybe "" (const ", WORKERS DEAD") (deadIn p), fromMaybe "-" (h >>= (.engine))
          , maybe "-" (printf "%.0f") (callRate p.statusLines)
          , maybe "-" (takeWhile isDigit) (listToMaybe (reverse p.statusLines) >>= after "cov: ")
          , shown ((.sent) <$> h), shown (h >>= (.received)), shown ((.mismatches) <$> h)
          , shown (field "shards" summary >>= Map.lookup s.name >>= field "break_groups" :: Maybe Int)
          , maybe "-" (<> " s ago") (show <$> (h >>= (.contact))) ]
        | (s, p) <- probes, let h = Map.lookup s.name hub ]
      widths = foldr (zipWith max . map length) (repeat 0) table
      rows = [ dropWhileEnd isSpace $ unwords [ take w (c <> repeat ' ') <> " " | (w, c) <- zip widths row ] | row <- table ]
  let died = [ s.host <> ": dead workers: " <> why | (s, p) <- probes, Just why <- [deadIn p] ]
  pure (title : rows <> died <> showBreaks summary, stopped || all ((.running) . snd) probes)

-- | Interrupt the shards of this run, fetch what they wrote, then stop the hub
-- and release the hosts. Can be repeated; a host that did not work stays
-- claimed.
stopRun :: FilePath -> Manifest -> IO ExitCode
stopRun home m = do
  say $ "stopping " <> show (length m.shards) <> " shards of " <> m.run <> ", they save their results first"
  results <- forConcurrently m.shards $ \s -> do
    r <- tryAny $ do
      void $ orThrow "cannot stop" $ remote m.ssh s.host stopScript [s.dir, s.unit, m.run] ""
      collectResults home m s
    case r of
      Right () -> do
        releaseHost m.ssh m.claimCmd m.run s.host
        True <$ say (s.host <> ": stopped, results in " <> resultsOf home s)
      Left e -> False <$ hPutStrLn stderr ("cluster: " <> s.host <> ": " <> oneLine (show e))
  unless m.isolated $ void $ orThrow "cannot stop the hub" $ local stopScript [home, hubUnit m.run m.generation, m.run]
  now <- getCurrentTime
  summary <- breaksOfRun home m
  encodeFile (home </> "summary.json") summary
  mapM_ putStrLn (showBreaks summary)
  if and results
    then ExitSuccess <$ writeFile (home </> "stopped") (show now <> "\n")
    else failure "some hosts could not be stopped, they are still claimed"

resultsOf :: FilePath -> Shard -> FilePath
resultsOf base s = base </> "results" </> T.unpack s.name

-- | Fetch what a stopped shard wrote.
collectResults :: FilePath -> Manifest -> Shard -> IO ()
collectResults base m s = do
  createDirectoryIfMissing True (resultsOf base s)
  let archive = resultsOf base s <> ".tar.gz"
  code <- withBinaryFile archive WriteMode $ \h ->
    withCreateProcess (remoteCommand m.ssh s.host resultsScript [s.dir]) { std_out = UseHandle h } $ \_ _ _ p -> waitForProcess p
  unless (code == ExitSuccess) $ ioError $ userError "cannot fetch the results"
  void $ orThrow "cannot unpack the results" $ local "tar -C \"$1\" -xzf \"$2\" && rm \"$2\"" [resultsOf base s, archive]

-- * Hub and tunnels

-- | The service on the launcher: the hub, and a tunnel to every shard.
serve :: FilePath -> Manifest -> IO ()
serve home m = do
  hSetBuffering stdout LineBuffering
  token <- loadToken (Just (home </> "token")) >>= either (ioError . userError) pure
  let options = (defaultHubOptions (home </> "hub") token)
        { port = m.hubPort, statusInterval = 2, logLine = stamped
        , conf = HubConf { reservationTimeout = 1800, allowUnproven = m.allowUnproven } } :: HubOptions
  race_ (runHub options (\p -> stamped $ "listening on 127.0.0.1:" <> show p)) $
    mapConcurrently_ tunnel m.shards
  where
  stamped line = do
    now <- formatTime defaultTimeLocale "%F %T" <$> getZonedTime
    putStrLn $ "[" <> now <> "] " <> line
  tunnel s = go (1 :: Int)
    where
    go pause = do
      begin <- getMonotonicTime
      stamped $ "tunnel to " <> s.host <> ": connecting"
      r <- tryAny $ readCreateProcessWithExitCode (proc m.ssh $ sshOptions <>
        [ "-N", "-T", "-o", "ExitOnForwardFailure=yes"
        , "-R", "127.0.0.1:" <> show s.port <> ":127.0.0.1:" <> show m.hubPort, "--", s.host ]) ""
      stamped $ "tunnel to " <> s.host <> " closed: "
        <> either (\e -> oneLine (show e)) (\(_, _, err) -> oneLine err) r
      now <- getMonotonicTime
      let pause' = if now - begin > 60 then 1 else min 60 (pause * 2)
      threadDelay (pause' * 1000000)
      go pause'

-- * Small helpers

-- | Do something for all hosts at once. A failure is only passed on when the
-- others are done as well: their scripts would go on after a cancellation, on
-- hosts that are released already.
onAll :: [a] -> (a -> IO b) -> IO [b]
onAll xs f = do
  results <- forConcurrently xs (tryAny . f)
  case [ e | Left e <- results ] of
    e:_ -> throwIO e
    [] -> pure [ r | Right r <- results ]

orElseIO :: IO a -> a -> IO a
orElseIO action fallback = either (\(_ :: SomeException) -> fallback) id <$> tryAny action

waitUntil :: Int -> IO Bool -> IO Bool
waitUntil seconds condition = isJust <$> timeout (seconds * 1000000) loop
  where loop = condition >>= \ok -> unless ok (threadDelay 100000 >> loop)

newToken :: IO String
newToken = withBinaryFile "/dev/urandom" ReadMode $ \h -> do
  bytes <- LBS.fromStrict . LBS.toStrict . LBS.take 32 <$> LBS.hGet h 32
  pure $ concatMap (printf "%02x" . fromEnum) (LBS.unpack bytes)

freePort :: IO Int
freePort = bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \s -> do
  Socket.bind s (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
  fromIntegral <$> Socket.socketPort s

-- | Ports for the ends of the tunnels, from the range that no system hands out
-- on its own.
distinctPorts :: Int -> Int -> IO [Int]
distinctPorts n used = go []
  where
  go acc | length acc == n = pure acc
         | otherwise = do
             p <- randomRIO (20000, 32000)
             go (if p == used || p `elem` acc then acc else p : acc)
