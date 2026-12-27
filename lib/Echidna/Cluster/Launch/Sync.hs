-- | Putting a running cluster on another commit of its suite, from the
-- launcher alone. Everything is prepared next to the running shards; they are
-- only stopped when every host has the new build.
module Echidna.Cluster.Launch.Sync
  ( SyncCommand(..)
  , syncParser
  , runSync
  , missingHandlers
  ) where

import Control.Applicative (optional, (<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (onException, throwIO)
import Control.Monad
import Data.Aeson (eitherDecodeFileStrict, encode, encodeFile, object, (.=))
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBSC
import Data.IORef
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock (getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import Options.Applicative (Parser, help, long, metavar, showDefault, strOption, value)
import System.Directory
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath
import System.IO
import System.Process
import System.Timeout (timeout)
import UnliftIO.Async (concurrently, forConcurrently)
import UnliftIO.Exception (finally, tryAny)

import EVM.Solidity (BuildOutput(..), Contracts(..), Method(..), SolcContract(..))

import Echidna.ABI (encodeSigWithName)
import Echidna.Cluster.History
import Echidna.Cluster.Hub.Log (parseLog)
import Echidna.Cluster.Hub.State (LogRecord(..))
import Echidna.Cluster.Launch
import Echidna.Cluster.Launch.Scripts
import Echidna.Cluster.Protocol (BuildReference(..))
import Echidna.Cluster.Replay (referenceFile, replayedFile)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Cluster (ImportedSequence(..))
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Solidity (Filter(..), SolConf(..))

data SyncCommand
  = Sync String (Maybe FilePath) String
  | AddNote String (Maybe FilePath) Text Text (Maybe Text)

syncParser :: Parser SyncCommand
syncParser =
      Sync <$> strOption (long "cluster-sync" <> metavar "RUN"
        <> help "Put a running cluster on a commit of its suite, taken from the checkout it was started in")
      <*> runsDirParser
      <*> strOption (long "ref" <> metavar "COMMIT" <> value "HEAD" <> showDefault <> help "Commit for --cluster-sync")
  <|> AddNote <$> strOption (long "cluster-note" <> metavar "RUN" <> help "Write a note on a group of breaks")
      <*> runsDirParser
      <*> strOption (long "group" <> metavar "GROUP" <> help "The group, as --cluster-status shows it")
      <*> strOption (long "note" <> metavar "TEXT" <> help "The note, for example the ID of a finding. It changes nothing else.")
      <*> optional (strOption (long "by" <> metavar "NAME" <> help "Who writes it. Default: the user name"))

-- | Gets a way to load a config with the command line the run was started with.
runSync :: ([String] -> FilePath -> IO EConfig) -> SyncCommand -> IO ExitCode
runSync loadConfig = \case
  Sync run dir ref -> withRun dir run $ \base m -> do
    stopped <- doesFileExist (base </> "stopped")
    if | stopped -> failure "the run is stopped"
       | m.pinned -> failure "the run is pinned to its build (--cluster-pin)"
       | m.isolated -> failure "isolated shards have no hub, so there is nothing to keep in step"
       | otherwise -> do
           let lock = runDir base m </> "syncing"
           free <- tryAny (createDirectory lock)
           case free of
             Left _ -> failure $ "another sync is running. If it is not, remove " <> lock
             Right () -> (tryAny (sync loadConfig base m ref) >>= either (failure . lines' . show) pure)
               `finally` removeDirectory lock
  AddNote run dir group note by -> withRun dir run $ \base m -> do
    summary <- breaksOfRun base m
    let known = [ g | list <- ["breaks", "breaks_with_unknown_reason"], g <- fromMaybe [] (field list summary) ]
    user <- maybe "unknown" T.pack . msum <$> mapM lookupEnv ["SUDO_USER", "USER", "LOGNAME"]
    now <- realToFrac <$> getPOSIXTime
    if Just group `notElem` map (field "group") known
      then failure $ "the run has no group " <> T.unpack group
      else do
        addToHistory (historyFile (runDir base m)) [Note { group, note, by = fromMaybe user by, at = now }]
        ExitSuccess <$ say "noted"
  where lines' = unwords . words

-- | Whitelisted handlers that the build does not have: Echidna would skip them
-- without a word.
missingHandlers :: BuildOutput -> Filter -> [Text]
missingHandlers output = \case
  Blacklist _ -> []
  Whitelist wanted -> filter (`Set.notMember` existing) wanted
  where
  Contracts contracts = output.contracts
  existing = Set.fromList
    -- written as the filter does: hevm's own signature is another for structs
    [ encodeSigWithName c.contractName (method.name, snd <$> method.inputs)
    | c <- Map.elems contracts, method <- Map.elems c.abiMap ]

sync :: ([String] -> FilePath -> IO EConfig) -> FilePath -> Manifest -> String -> IO ExitCode
sync loadConfig base m ref = do
  let home = runDir base m
  n <- nextGeneration home (m.generation + 1)
  let new = generationDir home n
  undo <- newIORef []
  let onFailure action = modifyIORef' undo (action :)
      unchanged = do
        say "the sync failed, the cluster stays as it is"
        readIORef undo >>= mapM_ tryAny
  (m', corpora, environment, token, replayer, freed) <- flip onException unchanged $ do
    createDirectory new
    onFailure $ removePathForcibly new
    (commit, configs, pool) <- export new
    say $ "commit " <> T.unpack commit <> ", generation " <> show n
    let names = [ name | (_, name, _) <- configs ]
        (staying, leaving) = partition ((`elem` names) . (.name)) m.shards
        kept = Map.fromList [ (s.name, s.slot) | s <- staying ]
        newNames = filter (`Map.notMember` kept) names
        taken = [ s.slot | s <- take (length newNames) leaving ]
        freed = drop (length newNames) leaving
        extra = length newNames - length taken
    candidates <- if extra == 0 then pure [] else do
      checked <- checkHosts m.ssh m.recipe.allowLauncher [ h | h <- pool, h.host `notElem` map (.host) m.shards ]
      forM_ checked $ \(h, r) -> either (\why -> say $ h.host <> ": rejected, " <> why) (const $ pure ()) r
      let good = [ h | (h, Right _) <- checked ]
      when (length good < extra) $ ioError $ userError $
        "there are " <> show extra <> " more config files than before, but only " <> show (length good) <> " free hosts"
      pure good

    (bundle, output, cryticArgs) <- prepare (new </> "export") new m.recipe.file configs
    removePathForcibly (new </> "export")
    forM_ configs $ \(path, _, cfg) -> case missingHandlers output cfg.solConf.methodFilter of
      [] -> pure ()
      missing -> ioError $ userError $ path <> " names handlers that the suite does not have: " <> T.unpack (T.unwords missing)
    environment <- readFile (base </> "env") >>= \s -> length s `seq` pure s
    token <- newToken
    writeFile (new </> "env") environment
    writeFile (new </> "token") (token <> "\n")

    say "deploying the new build once, to see what the shards have to match"
    let draft = m { generation = n, commit = Just commit, bundle, cryticArgs } :: Manifest
        firstConfig = case configs of { (path, _, _):_ -> path; [] -> "" }
    replayer <- startReplayer new draft firstConfig
    onFailure $ terminateProcess replayer.process
    awaitReference new m.recipe.startTimeout replayer
    -- most breaks are replayed while the old shards go on
    hPutStrLn replayer.input (base </> "hub" </> "hub.log") >> hFlush replayer.input

    fresh <- if extra == 0 then pure [] else claimHosts m.ssh m.claimCmd m.run extra candidates
    onFailure $ forM_ fresh $ \h -> releaseHost m.ssh m.claimCmd m.run h.host
    let slots = Map.union kept (Map.fromList (zip newNames (taken <> fresh)))
        places = [ (config, name, slots Map.! name) | (config, name, _) <- configs ]
    say $ "copying to " <> show (length places) <> " hosts, the shards still run"
    hubPort <- freePort
    ports <- distinctPorts (length places) hubPort
    let wanted = [ (h, h.dir </> (m.run <> "-g" <> show n <> "-" <> T.unpack name)) | (_, name, h) <- places ]
    onFailure $ void $ forConcurrently wanted $ \(h, dir) -> tryAny $ remote m.ssh h.host discardScript [dir] ""
    dirs <- onAll wanted $ \(h, dir) -> copyTo m.ssh new bundle h.host dir
    let shards = [ Shard { name, config, host = h.host, dir, port, slot = h
                         , unit = "echidna-" <> m.run <> "-g" <> show n <> "-" <> T.unpack name }
                 | ((config, name, h), dir, port) <- zip3 places dirs ports ]
    pure (draft { hubPort, shards } :: Manifest, Map.fromList [ (name, corpusDirOf cfg) | (_, name, cfg) <- configs ], environment, token, replayer, freed)

  -- from here on all shards switch together
  -- read to its end, as it may have to be written again
  oldToken <- readFile (base </> "token") >>= \s -> length s `seq` pure (takeWhile (/= '\n') s)
  begin <- getMonotonicTime
  say "every host has the new build, stopping the shards"
  stops <- forConcurrently m.shards $ \s -> (s,) <$> tryAny (orThrow (s.host <> ": cannot stop") $
    remote m.ssh s.host stopScript [s.dir, s.unit, m.run] "")
  let goBack why = do
        say $ why <> ". Going back to the old build"
        writeFile (base </> "token") (oldToken <> "\n")
        writeFile (base </> "env") environment
        running <- hubRuns
        unless running $ startHub base m
        back <- forConcurrently [ s | (s, Right _) <- stops ] $ \s -> tryAny (startShard base m environment oldToken s)
        forM_ [ e | Left e <- back ] $ \e -> say $ "cannot start it again: " <> show e
        unchanged
      hubRuns = (\(_, out, _) -> isJust (lookup "alive" (keyValues out))) <$> local probeScript [base, hubUnit m.run m.generation]
  case [ e | (_, Left e) <- stops ] of
    [] -> pure ()
    e:_ -> goBack "a shard cannot be stopped" >> throwIO e
  -- the shards are gone, so nothing is added to its log any more
  records <- flip onException (goBack "the hub cannot be stopped") $ do
    _ <- orThrow "cannot stop the hub" $ local stopScript [base, hubUnit m.run m.generation, m.run]
    BS.readFile (base </> "hub" </> "hub.log") >>= either (ioError . userError) (pure . fst) . parseLog
  writeManifest home m'

  let byOrigin = Map.fromListWith (flip (<>)) [ (s.origin, [s.txs]) | LogSequence { accepted = s } <- records ]
      -- those of a shard that is no more go to the first one
      orphans = concat $ Map.elems $ Map.withoutKeys byOrigin $ Set.fromList (map (.name) m'.shards)
      rechecks = Map.unionWith (<>) byOrigin $ Map.fromList [ (s.name, orphans) | s <- take 1 m'.shards ]
      startNew s = do
        let old = [ o | o <- m.shards, o.name == s.name, o.host == s.host ]
        let corpus = Map.findWithDefault "" s.name corpora
            from = case old of { o:_ -> o.dir; [] -> "" }
        _ <- orThrow (s.host <> ": cannot hand over the corpus") $ remote m.ssh s.host carryScript
          [from, s.dir, if null old then "" else corpus] (LBSC.unpack (encode (Map.findWithDefault [] s.name rechecks)))
        startShard new m' environment token s
  (started, hub) <- concurrently
    (forConcurrently m'.shards $ \s -> (s,) <$> tryAny (startNew s))
    (tryAny (startNewHub new m' replayer records))
  either (\e -> hPutStrLn stderr $ "cluster: the new hub does not start: " <> unwords (words (show e))) pure hub
  forM_ started $ \(s, r) -> either (\e -> hPutStrLn stderr $ "cluster: " <> s.host <> ": " <> unwords (words (show e))) pure r
  say $ show (sum (length <$> byOrigin)) <> " shared sequences go back to the shards, to be proven again on the new build"
  code <- awaitShards new m'
  end <- getMonotonicTime
  say $ "the shards were not fuzzing for up to " <> show (round (end - begin) :: Int) <> " seconds"

  -- the old ones have what they need, so their files can come in now
  say "collecting the results of the old build"
  collected <- forConcurrently m.shards $ \s -> do
    r <- tryAny $ collectResults base m s
    either (\e -> hPutStrLn stderr $ "cluster: " <> s.host <> ": " <> show e) pure r
    pure (either (const False) (const True) r)
  forM_ freed $ \s -> releaseHost m.ssh m.claimCmd m.run s.host
  now <- getCurrentTime
  writeFile (base </> "stopped") (show now <> "\n")
  breaksOfRun new m' >>= mapM_ putStrLn . showBreaks
  pure $ if code == ExitSuccess && and collected && null [ () | (_, Left _) <- started ] then ExitSuccess else ExitFailure 1
  where
  nextGeneration home n = doesPathExist (generationDir home n) >>= \used ->
    if used then nextGeneration home (n + 1) else pure n

  export new = do
    (code, out, err) <- local exportScript [m.recipe.suite, ref, new </> "export"]
    unless (null err) $ hPutStrLn stderr $ "cluster: " <> unwords (words err)
    commit <- case (code, lines out) of
      (ExitSuccess, [c]) -> pure (T.pack c)
      _ -> ioError $ userError "cannot take this commit from the checkout"
    let opts = LaunchOptions
          { configs = m.recipe.configs, pool = m.recipe.pool, isolated = False, dryRun = False
          , allowLauncher = m.recipe.allowLauncher, allowUnproven = m.allowUnproven, claimCmd = m.claimCmd
          , ssh = m.ssh, runsDir = Nothing, startTimeout = m.recipe.startTimeout, rts = m.recipe.rts, pinned = False }
    planned <- withCurrentDirectory (new </> "export") $
      plan opts m.recipe.args [m.recipe.file] (loadConfig (m.recipe.file : m.recipe.args))
    case planned of
      Left why -> ioError (userError why)
      Right (_, configs, pool) -> pure (commit, configs, pool)

  -- in the suite; one with an absolute path is the same for both builds
  corpusDirOf cfg = case cfg.campaignConf.corpusDir of
    Just dir | isRelative dir, ".." `notElem` splitDirectories dir -> dir
    _ -> ""

-- | The process that deployed the new build and replays the breaks on it.
data Replayer = Replayer { process :: ProcessHandle, input :: Handle }

startReplayer :: FilePath -> Manifest -> FilePath -> IO Replayer
startReplayer new m config = do
  let slot = PoolHost { host = "", workers = Just 1, mem = Nothing, rts = Nothing, arenas = Nothing, dir = "" }
      suite = new </> "bundle" </> "suite"
  encodeFile (new </> "replay.json") $ object ["isolated" .= True, "shard" .= ("replay" :: Text), "allowUnproven" .= True]
  output <- openFile (new </> "replay.log") WriteMode
  (stdin', _, _, process) <- createProcess (proc "sh" $
    [ "-c", "set -a; . \"$1\"; set +a; cd \"$2\" || exit 1; shift 2; exec \"$@\"", "sh", new </> "env", suite
    , "../bin/echidna", "--cluster-replay", new ] <> shardCommand m config slot (new </> "replay.json"))
    { std_in = CreatePipe, std_out = UseHandle output, std_err = UseHandle output }
  input <- maybe (ioError (userError "no pipe")) pure stdin'
  pure Replayer { process, input }

awaitReference :: FilePath -> Int -> Replayer -> IO ()
awaitReference new seconds replayer = do
  found <- timeout (seconds * 1000000) wait
  unless (found == Just True) $ do
    end <- readFile (new </> "replay.log") `orElseIO` ""
    ioError $ userError $ (if isJust found then "the new build does not deploy: " else "the new build does not deploy in time: ")
      <> unlines (reverse (take 15 (reverse (lines end))))
  where
  wait = doesFileExist (new </> referenceFile) >>= \case
    True -> pure True
    False -> getProcessExitCode replayer.process >>= \case
      Just _ -> pure False
      Nothing -> threadDelay 200000 >> wait

-- | Start the hub of the new generation with the breaks of the old one, each
-- replayed on the new build, and nothing else.
startNewHub :: FilePath -> Manifest -> Replayer -> [LogRecord] -> IO ()
startNewHub new m replayer records = do
  build <- eitherDecodeFileStrict (new </> referenceFile) >>= either (ioError . userError) pure
  LBS.writeFile (new </> "breaks.jsonl") (foldMap ((<> "\n") . encode) [ r | r@LogBreak {} <- records ])
  -- a failure here must not keep the shards without a hub
  replays <- (do hPutStrLn replayer.input (new </> "breaks.jsonl")
                 hClose replayer.input
                 timeout 600000000 (waitForProcess replayer.process) >>= \case
                   Just ExitSuccess -> eitherDecodeFileStrict (new </> replayedFile) >>= either (ioError . userError) pure
                   _ -> ioError (userError "it did not finish"))
    `orElseIO` mempty
  when (null replays && not (null [ () | LogBreak {} <- records ])) $
    say $ "the breaks could not be replayed, they stay open. See " <> new </> "replay.log"
  terminateProcess replayer.process
  now <- realToFrac <$> getPOSIXTime
  let commit = fromMaybe "" m.commit
      hubName = "g" <> T.pack (show m.generation) <> "-" <> T.take 12 commit <> "-" <> T.take 14 build.buildHash
      carried = carryOver hubName build commit now replays records
  createDirectoryIfMissing True (new </> "hub")
  LBS.writeFile (new </> "hub" </> "hub.log") (foldMap ((<> "\n") . encode) carried.records)
  addToHistory (historyFile (runDir new m)) carried.entries
  startHub new m
