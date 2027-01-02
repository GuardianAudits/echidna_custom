{-# LANGUAGE CPP #-}

module Echidna.UI where

import Brick
import Brick.BChan
import Brick.Widgets.Dialog qualified as B
import Control.Concurrent (killThread, threadDelay)
import Control.Exception (AsyncException, interruptible)
import Control.Monad
import Control.Monad.Catch
import Control.Monad.Reader
import Control.Monad.State.Strict hiding (state)
import Data.ByteString.Lazy qualified as BS
import Data.Functor ((<&>))
import Data.List (nub, (\\))
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
import Data.Sequence ((|>))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text, unpack)
import Data.Time
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Graphics.Vty qualified as Vty
import Graphics.Vty.Config (VtyUserConfig, defaultConfig, configInputMap)
import Graphics.Vty.CrossPlatform (mkVty)
import Graphics.Vty.Input.Events
import System.Console.ANSI (hNowSupportsANSI)
import System.Signal
import UnliftIO
  ( atomically, MonadUnliftIO, IORef, newIORef, atomicModifyIORef', modifyIORef', readIORef, hFlush, stdout , writeIORef, timeout, tryAny)
import UnliftIO.Concurrent hiding (killThread, threadDelay)

import EVM.Fetch qualified
import EVM.Types (Addr, Contract, VM, VMType(Concrete), W256)

import Echidna.ABI
import Echidna.Campaign (spawnListener)
import Echidna.Cluster.Breaks (breakSummary)
import Echidna.Cluster.Setup (clusterStatus)
import Echidna.Errors (ppErrorCount)
import Echidna.Evm2 (resetWorkerMachine)
import Echidna.LogicalCoverage (mergeLogicalCoverage, formatLogicalStatus)
import Echidna.Output.Corpus (saveCorpusEvent)
import Echidna.Output.JSON qualified
import Echidna.Types.Agent (runAgent)
import Echidna.Agent.Fuzzer (FuzzerAgent(..), markReplayed, runFuzzerAgent)
import Echidna.Agent.Symbolic (SymbolicAgent(..))
import Echidna.MCP (runStreamableMCPServer)
import Echidna.Onchain (showError)
import Echidna.HevmQueue (isShortenedLater, noteWaiting, unsureTests)
import Echidna.Shorten (allFuzzersDone, beforeDeadline, deadlineIn, markWorkerFinished, waitUntilDoneFor, withThreads)
import Echidna.Prune (startPruning)
import Echidna.SourceAnalysis.Slither (isEmptySlitherInfo)
import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Core (CoreKind(Foundry), coreOf, nameOf, placeOf, splitAmong)
import Echidna.Types.Coverage (coverageStats)
import Echidna.Types.Test (EchidnaTest(..), TestState(..), didFail, isOpen, isOptimizationTest, needsShrinking)
import Echidna.Types.Tx (Tx)
import Echidna.Types.Worker
import Echidna.UI.Report
import Echidna.UI.Widgets
import Echidna.Utility (firstLine, timePrefix, getTimestamp)
import Echidna.Worker (getNWorkers, workerIDToType, pushCampaignEvent)

data UIEvent =
  CampaignUpdated LocalTime [EchidnaTest] [WorkerState]
  | FetchCacheUpdated (Map Addr (Maybe Contract))
                      (Map Addr (Map W256 (Maybe W256)))
  | EventReceived (LocalTime, CampaignEvent)

-- | Gas tracking state for calculating gas consumption rate
data GasTracker = GasTracker
  { lastUpdateTime :: LocalTime
  , totalGasConsumed :: Int
  }

-- | How often a fuzz worker that crashes again and again is started again before it
-- stays dead.
maxWorkerRestarts :: Int
maxWorkerRestarts = 3

-- | The same for a symbolic worker. It makes no random choices, so what crashed it
-- once mostly does so again.
maxSymbolicRestarts :: Int
maxSymbolicRestarts = 1

-- | After so many seconds without a crash a fuzz worker has one restart more again.
restartRefillSec :: Word64
restartRefillSec = 3600

-- | How often a worker can be started again.
data RestartBudget = RestartBudget
  { burst  :: !Int
    -- ^ So often when the crashes come one after the other
  , refill :: !(Maybe Word64)
    -- ^ Nanoseconds without a crash that give back one of them. Nothing: none comes back
  }

budgetOf :: WorkerType -> RestartBudget
budgetOf = \case
  FuzzWorker -> RestartBudget { burst = maxWorkerRestarts, refill = Just $ restartRefillSec * 1_000_000_000 }
  SymbolicWorker -> RestartBudget { burst = maxSymbolicRestarts, refill = Nothing }

-- | How many restarts are left after the one for this crash. Nothing: there is none for
-- it. Takes the nanoseconds since the crash before, and what was left after that one.
spendRestart :: RestartBudget -> Word64 -> Int -> Maybe Int
spendRestart budget healthy left
  | available > 0 = Just (available - 1)
  | otherwise = Nothing
  where
  refilled = maybe 0 (healthy `div`) budget.refill
  available = fromIntegral $ min (fromIntegral budget.burst) (fromIntegral left + refilled)

data Restart = Restart
  { number :: !Int
    -- ^ 1 for the first one of this worker
  , spent  :: !Int
    -- ^ How many of the budget are gone with this one
  }

-- | Run an action and, when it crashes, run it again, as long as the budget allows. The
-- action gets how many restarts there were before it, the handler the restart that
-- comes now and the reason. 'Left' is the crash after which none was left.
--
-- Asynchronous exceptions are no crashes: somebody wants the thread to end. They
-- go through at once, and so does whatever the handler throws.
runSupervisedBudget
  :: RestartBudget
  -> IO Word64 -- ^ A clock that never goes back, in nanoseconds
  -> (Int -> IO a)
  -> (Restart -> SomeException -> IO ())
  -> IO (Either SomeException a)
runSupervisedBudget budget clock act beforeRestart = clock >>= go 0 budget.burst
  where
  go done left since = tryAny (act done) >>= \case
    Right result -> pure (Right result)
    Left e -> do
      now <- clock
      case spendRestart budget (now - since) left of
        Nothing -> pure (Left e)
        Just left' -> do
          beforeRestart Restart { number = done + 1, spent = budget.burst - left' } e
          go (done + 1) left' now

-- | The same with so many restarts and no more. The handler gets the number of the restart.
runSupervised :: Int -> (Int -> IO a) -> (Int -> SomeException -> IO ()) -> IO (Either SomeException a)
runSupervised restarts act beforeRestart =
  runSupervisedBudget RestartBudget { burst = restarts, refill = Nothing } (pure 0) act $ \restart -> beforeRestart restart.number

-- | Why a campaign with these dead fuzz workers is not worth its time any more: fewer
-- than half are alive, or none of a kind that it had. Takes the kinds of the config and
-- the number of fuzz workers.
belowWorkerFloor :: [CoreKind] -> Int -> Set WorkerId -> Maybe String
belowWorkerFloor cores total dead
  | alive * 2 < total = Just $ "only " <> show alive <> " of " <> show total <> " fuzz workers are alive"
  | kind : _ <- gone = Just $ "no " <> nameOf kind <> " worker is alive"
  | otherwise = Nothing
  where
  workers = [0 .. total - 1]
  living = filter (`Set.notMember` dead) workers
  alive = length living
  -- not all kinds of the config: with few workers some never had one
  gone = nub (coreOf cores <$> workers) \\ (coreOf cores <$> living)

-- | Too many fuzz workers died, see 'belowWorkerFloor', or there were too many errors that nobody
-- expected, see 'Echidna.Errors.noteUnexpectedError'. It comes after the last report, so that the
-- program ends with an error code.
newtype CampaignAbortedException = CampaignAbortedException String
  deriving (Eq, Show)

instance Exception CampaignAbortedException where
  displayException (CampaignAbortedException reason) = "the campaign was stopped: " <> reason

-- | An action that does something the first time only, or never.
onceIf :: Bool -> IO () -> IO (IO ())
onceIf wanted act = do
  pendingRef <- newIORef wanted
  pure $ mask_ $ atomicModifyIORef' pendingRef (False,) >>= (`when` act)

-- | The state of a worker with what it did before its crashes. The first argument
-- is 'logicalCoverageMaxReasons', the second one what it did then.
withEarlier :: Int -> WorkerState -> WorkerState -> WorkerState
withEarlier maxReasons earlier worker = worker
  { ncallseqs = earlier.ncallseqs + worker.ncallseqs
  , ncalls = earlier.ncalls + worker.ncalls
  , totalGas = earlier.totalGas + worker.totalGas
  , usedStarts = Map.unionWith (\(began, found) (began', found') -> (began + began', found + found')) earlier.usedStarts worker.usedStarts
  , beginnings = Map.unionWith (+) earlier.beginnings worker.beginnings
  , storedStats = earlier.storedStats <> worker.storedStats
  , sampledFunctions = Map.unionWith mergeSampleStats earlier.sampledFunctions worker.sampledFunctions
  , logicalCoverage = mergeLogicalCoverage maxReasons [earlier.logicalCoverage, worker.logicalCoverage]
    -- the reports name the seed of the campaign, not the one it went on with
  , genDict = worker.genDict { defSeed = earlier.genDict.defSeed }
  }

-- | The same worker, but all that 'withEarlier' adds is still to be done.
withoutCounts :: WorkerState -> WorkerState
withoutCounts worker = worker
  { ncallseqs = 0
  , ncalls = 0
  , totalGas = 0
  , usedStarts = mempty
  , beginnings = mempty
  , storedStats = mempty <$ worker.storedStats
  , sampledFunctions = mempty
  , logicalCoverage = initialWorkerState.logicalCoverage
  }

-- | What a worker did before its last crash.
data Earlier = Earlier
  { restarts :: !Int
  , did      :: !WorkerState
  }

totalRestarts :: Map WorkerId Earlier -> Int
totalRestarts earlier = sum $ (.restarts) <$> Map.elems earlier

-- | The states of all workers, with what they did before their crashes. The first
-- argument is 'logicalCoverageMaxReasons'.
workerStates :: MonadIO m => Int -> IORef (Map WorkerId Earlier) -> [IORef WorkerState] -> m [WorkerState]
workerStates maxReasons earlierRef stateRefs = do
  earlier <- readIORef earlierRef
  forM (zip [0 ..] stateRefs) $ \(workerId, stateRef) ->
    maybe id (withEarlier maxReasons . (.did)) (Map.lookup workerId earlier) <$> readIORef stateRef

-- | A file of the start corpus
type StartFile = (FilePath, IO (Maybe [Tx]))

-- | What one run of a worker gets, the first one or one after a crash.
data WorkerRun = WorkerRun
  { seed       :: !Int
  , testLimit  :: !Int
    -- ^ Calls that are left
  , startFiles :: ![StartFile]
  , timeLeft   :: !Int
    -- ^ Microseconds until the time limit, negative when there is none. 'superviseWorker'
    -- ends the run then
  }

-- | A worker from its start to its end, over all crashes, and what it needs for that.
data WorkerLife = WorkerLife
  { conf         :: !CampaignConf
  , workerId     :: !WorkerId
  , seed         :: !Int
    -- ^ That of the campaign
  , testLimit    :: !Int
  , startFiles   :: ![StartFile]
  , timeLimit    :: !(Maybe Int)
    -- ^ Seconds, for all runs together
  , stateRef     :: !(IORef WorkerState)
  , earlierRef   :: !(IORef (Map WorkerId Earlier))
  , run          :: WorkerRun -> IO ()
    -- ^ It says itself that the worker stopped when it comes to its end
  , shrink       :: IO ()
    -- ^ After the time limit: what is still to be shortened
  , resetMachine :: IO ()
  , replayDone   :: IO ()
    -- ^ The campaign does not wait for the start files of this worker any more. It can
    -- come more than once, see 'onceIf'
  , staysDead    :: IO ()
    -- ^ There are no restarts left
  , clock        :: IO Word64
  , describe     :: SomeException -> String
  , emit         :: CampaignEvent -> IO ()
  }

-- | Run a worker, and again after a crash. However it ends, 'WorkerStopped' comes once:
-- the campaign waits for it.
--
-- Only the runs and the shortening can be killed. In between the exception would
-- leave the thread without that event. Fork it with 'mask_' for the same reason.
superviseWorker :: WorkerLife -> IO ()
superviseWorker life = mask_ $ do
  -- the start files that this worker has not begun yet
  unreadRef <- newIORef life.startFiles
  maybeStopReason <- catches (interruptible $ do
      began <- life.clock
      runSupervisedBudget budget life.clock (runOnce unreadRef began) (beforeRestart unreadRef) <&> \case
        Right (Just ()) -> Nothing -- Agent finished and pushed event
        Right Nothing -> Just TimeLimitReached
        Left e -> Just $ Crashed (life.describe e)
    )
    [ Handler $ \(e :: AsyncException) -> pure $ Just (Killed (show e))
    , Handler $ \(e :: SomeException)  -> pure $ Just (Crashed (life.describe e))
    ]
  life.replayDone
  forM_ maybeStopReason $ \stopReason ->
    beforeStop stopReason `finally` life.emit (WorkerEvent life.workerId workerType (WorkerStopped stopReason))
  where
  workerType = workerIDToType life.conf life.workerId
  budget = budgetOf workerType
  name = "worker " <> show life.workerId
  isFoundry = workerType == FuzzWorker && coreOf life.conf.cores life.workerId == Foundry
  -- the same choices could lead to the same crash. No other worker has this seed
  seedAfter restarts = life.seed + restarts * getNWorkers life.conf

  -- the same time limit for all restarts
  timeLeftSince began = case life.timeLimit of
    Just seconds | seconds >= 0 -> do
      now <- life.clock
      pure $ max 0 $ seconds * 1_000_000 - fromIntegral ((now - began) `div` 1_000)
    _ -> pure (-1)

  runOnce :: IORef [StartFile] -> Word64 -> Int -> IO (Maybe ())
  runOnce unreadRef began restarts = do
    earlier <- Map.lookup life.workerId <$> readIORef life.earlierRef
    -- The core of a foundry worker is a new one that knows no file. The others
    -- find in the corpus what they have replayed, and a file that crashed them
    -- would only do it again.
    unread <- if isFoundry then pure life.startFiles else readIORef unreadRef
    timeLeft <- timeLeftSince began
    timeout timeLeft $ life.run WorkerRun
      { seed = seedAfter restarts
      , testLimit = maybe life.testLimit (\before -> max 0 $ life.testLimit - before.did.ncalls) earlier
      , startFiles = [ (file, modifyIORef' unreadRef (drop 1) >> readTxs) | (file, readTxs) <- unread ]
      , timeLeft
      }

  beforeRestart :: IORef [StartFile] -> Restart -> SomeException -> IO ()
  beforeRestart unreadRef restart e = do
    life.resetMachine
    crashed <- readIORef life.stateRef
    mapM_ killThread crashed.runningThreads
    writeIORef life.stateRef (withoutCounts crashed) { workerId = life.workerId, runningThreads = [], startFile = Nothing }
    -- without its dictionary, which can be large
    let own = crashed { genDict = emptyDict { defSeed = life.seed + placeOf life.conf.cores life.workerId } } :: WorkerState
        add :: Earlier -> Earlier -> Earlier
        add new old = Earlier { restarts = new.restarts, did = withEarlier life.conf.logicalCoverageMaxReasons old.did new.did }
    atomicModifyIORef' life.earlierRef $ \earlier ->
      (Map.insertWith add life.workerId Earlier { restarts = restart.number, did = own } earlier, ())
    -- An agent that gets start files says itself when they are done. After a crash in
    -- the last one there are none for the next agent.
    unread <- readIORef unreadRef
    when (null unread && not isFoundry) life.replayDone
    life.emit $ Failure $ name <> " crashed (" <> firstLine (life.describe e)
      <> "); restarting (" <> show restart.spent <> "/" <> show budget.burst <> ", seed=" <> show (seedAfter restart.number) <> ")"

  beforeStop :: WorkerStopReason -> IO ()
  beforeStop = \case
    Crashed why -> do
      modifyIORef' life.stateRef $ \worker -> worker { workerId = life.workerId, diedOf = Just $ firstLine why }
      restarts <- maybe 0 (.restarts) . Map.lookup life.workerId <$> readIORef life.earlierRef
      life.emit $ Failure $ "WARNING: " <> name <> " is dead and stays so, it crashed ("
        <> firstLine why <> ") after " <> show restarts <> " restarts"
      life.staysDead
    -- When a fuzz worker is interrupted by timeout, tests may not have
    -- finished shrinking. Run a shrink-only pass outside the timeout.
    -- (See github.com/crytic/echidna/issues/839)
    TimeLimitReached | workerType == FuzzWorker ->
      tryAny (interruptible life.shrink) >>= \case
        Left e -> life.emit $ Failure $ name <> " shrink pass crashed: " <> firstLine (life.describe e)
        Right () -> pure ()
    _ -> pure ()

-- | Set up and run an Echidna 'Campaign' and display interactive UI or
-- print non-interactive output in desired format at the end. The environment that comes back
-- also has what waits for hevm, see 'withThreads'
ui
  :: (MonadCatch m, MonadReader Env m, MonadUnliftIO m)
  => VM Concrete -- ^ Initial VM state
  -> GenDict
  -> [(FilePath, IO (Maybe [Tx]))]
  -> Maybe Text
  -> m (Env, [WorkerState])
ui vm dict initialCorpus cliSelectedContract = do
  (env, stopBeside) <- liftIO . flip withThreads vm =<< ask
  fmap (env,) $ local (const env) $ campaign env stopBeside vm dict initialCorpus cliSelectedContract

campaign
  :: (MonadCatch m, MonadReader Env m, MonadUnliftIO m)
  => Env
  -> IO () -- ^ Ends what runs beside the workers, see 'withThreads'
  -> VM Concrete
  -> GenDict
  -> [(FilePath, IO (Maybe [Tx]))]
  -> Maybe Text
  -> m [WorkerState]
campaign env stopBeside vm dict initialCorpus cliSelectedContract = do
  conf <- asks (.cfg)
  terminalPresent <- liftIO isTerminal

  let
    nFuzzWorkers = getNFuzzWorkers conf.campaignConf
    nworkers = getNWorkers conf.campaignConf

    effectiveMode = case conf.uiConf.operationMode of
      Interactive | not terminalPresent -> NonInteractive Text
      other -> other

    -- Distribute over all workers, could be slightly bigger overall due to
    -- ceiling but this doesn't matter. In verification mode there are no
    -- fuzz workers (only a symbolic worker), so guard against div-by-zero.
    perWorkerTestLimit
      | nFuzzWorkers == 0 = conf.campaignConf.testLimit
      | otherwise = ceiling
          (fromIntegral conf.campaignConf.testLimit / fromIntegral nFuzzWorkers :: Double)

    kinds = coreOf conf.campaignConf.cores <$> [0 .. nFuzzWorkers - 1]
    corpusChunks = splitAmong kinds initialCorpus ++ repeat []
    initialCorpusReplayWorkers =
      length $ filter (not . null) (take nFuzzWorkers corpusChunks)

  liftIO $
    resetInitialCorpusReplayState env.initialCorpusReplayRef initialCorpusReplayWorkers
  corpusSaverStopVar <- spawnListener (saveCorpusEvent env)
  -- what workers did before they crashed, by their number
  earlierRef <- liftIO $ newIORef Map.empty
  -- the fuzz workers that stay dead, and why the campaign ends before its time
  deadRef <- liftIO $ newIORef Set.empty
  abortRef <- liftIO $ newIORef Nothing
  workersVar <- newEmptyMVar
  -- for the first worker that ends with failures that hevm has not seen
  noteWaitingOnce <- liftIO $ onceIf True $ noteWaiting env

  let
    -- Ends the campaign, for the first reason that comes. The caller can be a worker or one of the
    -- threads that 'stopBeside' ends, so another thread does all of it: one that ends itself cannot
    -- go on with the others. It waits for all workers to be there. The caller only waits for what
    -- is said here, so that its own 'WorkerStopped' and the end of the log come after that.
    abortWithReason :: String -> IO ()
    abortWithReason reason = do
      first <- atomicModifyIORef' abortRef $ \case
        Nothing -> (Just reason, True)
        before -> (before, False)
      when first $ do
        pushCampaignEvent env $ Failure $ "FATAL: stopping campaign: " <> reason
        saidVar <- newEmptyMVar
        void $ forkIO $ do
          (stopBeside >> noteWaiting env) `finally` putMVar saidVar ()
          readMVar workersVar >>= stopWorkers
        takeMVar saidVar

    -- A fuzz worker stays dead. It calls this itself.
    buryFuzzer workerId = do
      markWorkerFinished env workerId
      dead <- atomicModifyIORef' deadRef $ \before -> let now = Set.insert workerId before in (now, now)
      forM_ (belowWorkerFloor conf.campaignConf.cores nFuzzWorkers dead) abortWithReason

    spawnWorkers = do
      workers <- forM (zip corpusChunks [0..(nworkers-1)]) $
        liftIO . uncurry (spawnWorker earlierRef buryFuzzer noteWaitingOnce perWorkerTestLimit)
      putMVar workersVar workers
      pure workers

    statesOf workers = workerStates conf.campaignConf.logicalCoverageMaxReasons earlierRef (map snd workers)

    -- after the last report
    finish states = liftIO (readIORef abortRef) >>= maybe (pure states) (throwM . CampaignAbortedException)

  liftIO $ writeIORef env.abortCampaign abortWithReason
  pruners <- liftIO $ startPruning env vm dict.defSeed

  case effectiveMode of
    Interactive -> do
      -- Channel to push events to update UI
      uiChannel <- liftIO $ newBChan 1000

      let forwardEvent ev =
            void $ writeBChanNonBlocking uiChannel $ EventReceived ev

      -- Attach the log/event forwarder before workers start so early worker
      -- events (like startup logs) are not lost by dupTChan.
      uiEventsForwarderStopVar <- spawnListener forwardEvent
      liftIO $ pushCampaignEvent env $ ServerLog $ ppCampaignFeedback conf.campaignConf
      workers <- spawnWorkers

      when conf.mcpConf.enabled $ do
        liftIO $ pushCampaignEvent env (ServerLog ("MCP Server running at http://" ++ unpack conf.mcpConf.host ++ ":" ++ show conf.mcpConf.port ++ "/mcp"))
        void $ liftIO $ forkIO $ runStreamableMCPServer env vm (statesOf workers)

      ticker <- liftIO . forkIO . forever $ do
        threadDelay 200_000 -- 200 ms

        now <- getTimestamp
        tests <- traverse readIORef env.testRefs
        states <- statesOf workers
        writeBChan uiChannel (CampaignUpdated now tests states)

        -- TODO: remove and use events for this
        (c, s) <- EVM.Fetch.getCacheState env.fetchSession
        writeBChan uiChannel (FetchCacheUpdated c s)

      -- UI initialization
      let buildVty = do
            v <- mkVty =<< vtyConfig
            let output = Vty.outputIface v
            when (Vty.supportsMode output Vty.Mouse) $
              Vty.setMode output Vty.Mouse True
            pure v
      initialVty <- liftIO buildVty
      app <- customMain initialVty buildVty (Just uiChannel) <$> monitor

      liftIO $ do
        tests <- traverse readIORef env.testRefs
        now <- getTimestamp
        let uiState = UIState {
            campaigns = [initialWorkerState] -- ugly, fix me
          , workersAlive = nworkers
          , status = Uninitialized
          , timeStarted = now
          , timeStopped = Nothing
          , now = now
          , slitherSucceeded = not $ isEmptySlitherInfo env.slitherInfo
          , fetchedContracts = mempty
          , fetchedSlots = mempty
          , fetchedDialog = B.dialog (Just $ str " Fetched contracts/slots ") Nothing 80
          , displayFetchedDialog = False
          , displayLogPane = True
          , displayTestsPane = True
          , focusedPane = TestsPane
          , events = mempty
          , corpusSize = 0
          , coverage = 0
          , numCodehashes = 0
          , edges = 0
          , lastNewCov = now
          , tests
          , campaignWidget = emptyWidget -- temporary, will be overwritten below
          }
        initialCampaignWidget <- runReaderT (campaignStatus uiState) env
        void $ app uiState { campaignWidget = initialCampaignWidget }

      -- Exited from the UI, stop the workers, not needed anymore
      -- first the threads beside them: what these find has to be written too
      liftIO $ stopBeside >> noteWaiting env
      stopWorkers workers

      -- wait for all events to be processed
      forM_ [uiEventsForwarderStopVar, corpusSaverStopVar] takeMVar
      liftIO stopBeside

      liftIO $ mapM_ killThread (ticker : pruners)

      states <- statesOf workers
      liftIO . putStrLn =<< ppCampaign states

      finish states

    NonInteractive outputFormat -> do
      serverStopVar <- newEmptyMVar

      let forwardEvent ev = do
            msg <- runReaderT (ppLogLine vm ev) env
            putStrLn msg
      -- Attach the log/event forwarder before workers start so early worker
      -- events (like startup logs) are not lost by dupTChan.
      uiEventsForwarderStopVar <- spawnListener forwardEvent
      liftIO $ pushCampaignEvent env $ ServerLog $ ppCampaignFeedback conf.campaignConf
      workers <- spawnWorkers

      -- Handles ctrl-c
      liftIO $ forM_ [sigINT, sigTERM] $ \sig ->
        let handler _ = do
              -- first the threads beside them: what these find has to be written too
              stopBeside
              noteWaiting env
              stopWorkers workers
              void $ tryPutMVar serverStopVar ()
        in installHandler sig handler

      -- Track last update time and gas for delta calculation
      startTime <- liftIO getTimestamp
      lastUpdateRef <- liftIO $ newIORef $ GasTracker startTime 0

      let printStatus = do
            states <- liftIO $ statesOf workers
            time <- timePrefix <$> getTimestamp
            restarts <- totalRestarts <$> readIORef earlierRef
            line <- statusLine env restarts states lastUpdateRef
            let statusMsg = time <> "[status] " <> line
            putStrLn statusMsg
            hFlush stdout

      when conf.mcpConf.enabled $ do
        liftIO $ pushCampaignEvent env (ServerLog ("MCP Server running at http://" ++ unpack conf.mcpConf.host ++ ":" ++ show conf.mcpConf.port ++ "/mcp"))
        void $ liftIO $ forkIO $ runStreamableMCPServer env vm (statesOf workers)

      ticker <- liftIO . forkIO . forever $ do
        threadDelay 3_000_000 -- 3 seconds
        printStatus

      -- wait for all events to be processed
      forM_ [uiEventsForwarderStopVar, corpusSaverStopVar] takeMVar
      liftIO stopBeside

      liftIO $ mapM_ killThread (ticker : pruners)

      -- print final status regardless of the last scheduled update
      liftIO printStatus

      states <- liftIO $ statesOf workers

      case outputFormat of
        JSON -> liftIO $ do
          restarts <- totalRestarts <$> readIORef earlierRef
          BS.putStr =<< Echidna.Output.JSON.encodeCampaign env restarts states
        Text -> do
          liftIO . putStrLn =<< ppCampaign  states
        None ->
          pure ()
      finish states

  where

  spawnWorker earlierRef buryFuzzer noteWaitingOnce testLimit corpusChunk workerId = do
    stateRef <- newIORef initialWorkerState
    replayDone <- onceIf (not $ null corpusChunk) (markReplayed env)
    let
      bus = env.bus
      workerType = workerIDToType env.cfg.campaignConf workerId
      life = WorkerLife
        { conf = env.cfg.campaignConf
        , workerId
        , seed = dict.defSeed
        , testLimit
        , startFiles = corpusChunk
        , timeLimit = env.cfg.uiConf.maxTime
        , stateRef
        , earlierRef
        , run = \now -> do
            let dict' = dict { defSeed = now.seed }
            case workerType of
              FuzzWorker ->
                runFuzzerAgent replayDone (FuzzerAgent workerId workerId vm dict' now.startFiles now.testLimit stateRef True) bus env
              SymbolicWorker ->
                runAgent (SymbolicAgent workerId vm dict' initialCorpus cliSelectedContract stateRef) bus env
        , shrink = do
            markWorkerFinished env workerId
            tests <- traverse readIORef env.testRefs
            deadline <- deadlineIn env.cfg.campaignConf.shrinkTimeout
            let
              -- the same agent loop: testLimit=0 means no fuzzing, only shrink
              shrinkAsAgent = do
                ended <- beforeDeadline deadline $ do
                  -- a state of its own: the agent starts from an empty one, and
                  -- the calls and logical coverage of the campaign must stay
                  shrinkRef <- newIORef initialWorkerState
                  runAgent (FuzzerAgent workerId workerId vm dict [] 0 shrinkRef False) bus env
                -- the line in the report is only for what the threads beside the workers shorten
                when (isNothing ended) $ pushCampaignEvent env $ Failure "Shortening deadline reached (shrinkTimeout)"
              -- what the threads beside the workers leave to this one: the failures of an
              -- echidna worker, and optimization tests, which the first worker closes
              isOwn test = needsShrinking test && not (isShortenedLater env test)
                && (isOpen test || test.workerId == Just workerId)
            case env.hevmQueue of
              Nothing -> when (any needsShrinking tests) shrinkAsAgent
              Just _ -> do
                when (any isOwn tests) shrinkAsAgent
                void $ waitUntilDoneFor workerId env.cfg.campaignConf.shrinkTimeout env vm
                -- while others fuzz, what waits is not left behind
                ended <- allFuzzersDone env
                unsure <- unsureTests env
                when (ended && not (null unsure)) noteWaitingOnce
        , resetMachine = resetWorkerMachine env workerId
        , replayDone
        , staysDead = when (workerType == FuzzWorker) $ buryFuzzer workerId
        , clock = getMonotonicTimeNSec
        , describe = showError env
        , emit = pushCampaignEvent env
        }
    threadId <- mask_ $ forkIO $ superviseWorker life
    pure (threadId, stateRef)

 -- | Order the workers to stop immediately
stopWorkers :: MonadIO m => [(ThreadId, IORef WorkerState)] -> m ()
stopWorkers workers =
  forM_ workers $ \(threadId, workerStateRef) -> do
    workerState <- readIORef workerStateRef
    liftIO $ mapM_ killThread (threadId : workerState.runningThreads)

vtyConfig :: IO VtyUserConfig
vtyConfig = do
  pure defaultConfig { configInputMap = [
    (Nothing, "\ESC[6;2~", EvKey KPageDown [MShift]),
    (Nothing, "\ESC[5;2~", EvKey KPageUp [MShift])
    ] }

-- | Check if we should stop drawing (or updating) the dashboard, then do the right thing.
monitor :: MonadReader Env m => m (App UIState UIEvent Name)
monitor = do
  let
    drawUI :: UIState -> [Widget Name]
    drawUI uiState =
      [ if uiState.displayFetchedDialog
           then fetchedDialogWidget uiState
           else emptyWidget
      , uiState.campaignWidget ]

    toggleFocus :: UIState -> UIState
    toggleFocus state =
      case state.focusedPane of
        TestsPane | state.displayLogPane   -> state { focusedPane = LogPane }
        LogPane   | state.displayTestsPane -> state { focusedPane = TestsPane }
        _ -> state

    refocusIfNeeded :: UIState -> UIState
    refocusIfNeeded state = if
      (state.focusedPane == TestsPane && not state.displayTestsPane) ||
      (state.focusedPane == LogPane && not state.displayLogPane)
      then toggleFocus state else state

    focusedViewportScroll :: UIState -> ViewportScroll Name
    focusedViewportScroll state = case state.focusedPane of
      TestsPane -> viewportScroll TestsViewPort
      LogPane   -> viewportScroll LogViewPort

    onEvent env = \case
      AppEvent (CampaignUpdated now tests c') -> do
        state <- get
        let updatedState = state { campaigns = c', status = Running, now, tests }
        newWidget <- liftIO $ runReaderT (campaignStatus updatedState) env
        -- intentionally using lazy modify here, so unnecessary widget states don't get computed
        modify $ const updatedState { campaignWidget = newWidget }
      AppEvent (FetchCacheUpdated contracts slots) ->
        modify' $ \state ->
          state { fetchedContracts = contracts
                , fetchedSlots = slots }
      AppEvent (EventReceived event@(time,campaignEvent)) -> do
        modify' $ \state -> state { events = state.events |> event }

        case campaignEvent of
          WorkerEvent _ _ (NewCoverage { points, numCodehashes, edges, corpusSize }) ->
            modify' $ \state ->
              state { coverage = max state.coverage points -- max not really needed
                    , corpusSize
                    , numCodehashes
                    , edges
                    , lastNewCov = time
                    }
          WorkerEvent _ _ (WorkerStopped _) ->
            modify' $ \state ->
              state { workersAlive = state.workersAlive - 1
                    , timeStopped = if state.workersAlive == 1
                                       then Just time else Nothing
                    }

          _ -> pure ()
      VtyEvent (EvKey (KChar 'f') _) ->
        modify' $ \state ->
          state { displayFetchedDialog = not state.displayFetchedDialog }
      VtyEvent (EvKey (KChar 'l') _) ->
        modify' $ \state ->
          refocusIfNeeded $ state { displayLogPane = not state.displayLogPane }
      VtyEvent (EvKey (KChar 't') _) ->
        modify' $ \state ->
          refocusIfNeeded $ state { displayTestsPane = not state.displayTestsPane }
      VtyEvent (EvKey direction _) | direction == KPageUp || direction == KPageDown -> do
        state <- get
        let vp = focusedViewportScroll state
        vScrollPage vp (if direction == KPageDown then Down else Up)
      VtyEvent (EvKey direction _) | direction == KUp || direction == KDown -> do
        state <- get
        let vp = focusedViewportScroll state
        vScrollBy vp (if direction == KDown then 1 else -1)
      VtyEvent (EvKey k []) | k == KChar '\t' || k ==  KBackTab ->
        -- just two panes, so both keybindings just toggle the active one
        modify' toggleFocus
      VtyEvent (EvKey KEsc _)                         -> halt
      VtyEvent (EvKey (KChar 'c') l) | MCtrl `elem` l -> halt
      MouseDown (SBClick el n) _ _ _ ->
        case n of
          TestsViewPort -> do
            modify' $ \state -> state { focusedPane = TestsPane }
            let vp = viewportScroll TestsViewPort
            case el of
              SBHandleBefore -> vScrollBy vp (-1)
              SBHandleAfter  -> vScrollBy vp 1
              SBTroughBefore -> vScrollBy vp (-10)
              SBTroughAfter  -> vScrollBy vp 10
              SBBar          -> pure ()
          LogViewPort -> do
            modify' $ \state -> state { focusedPane = LogPane }
            let vp = viewportScroll LogViewPort
            case el of
              SBHandleBefore -> vScrollBy vp (-1)
              SBHandleAfter  -> vScrollBy vp 1
              SBTroughBefore -> vScrollBy vp (-10)
              SBTroughAfter  -> vScrollBy vp 10
              SBBar          -> pure ()
          _ -> pure ()
      _ -> pure ()

  env <- ask
  pure $ App { appDraw = drawUI
             , appStartEvent = pure ()
             , appHandleEvent = onEvent env
             , appAttrMap = const attrs
             , appChooseCursor = neverShowCursor
             }

-- | Heuristic check that we're in a sensible terminal (not a pipe)
isTerminal :: IO Bool
isTerminal = hNowSupportsANSI stdout

-- | Composes a compact text status line of the campaign
statusLine
  :: Env
  -> Int -- ^ Restarts of all workers
  -> [WorkerState]
  -> IORef GasTracker  -- Gas consumption tracking state
  -> IO String
statusLine env restarts states lastUpdateRef = do
  tests <- traverse readIORef env.testRefs
  (points, _) <- coverageStats env.coveragePoints env.coverageRefInit env.coverageRefRuntime
  corpusSizes <- ppCorpusSizes env
  now <- getTimestamp
  let totalCalls = sum ((.ncalls) <$> states)
  let totalGas = sum ((.totalGas) <$> states)

  -- Calculate delta-based gas/s
  gasTracker <- readIORef lastUpdateRef
  let deltaTime = round $ diffLocalTime now gasTracker.lastUpdateTime
  let deltaGas = totalGas - gasTracker.totalGasConsumed
  let gasPerSecond = if deltaTime > 0 then deltaGas `div` deltaTime else 0
  writeIORef lastUpdateRef $ GasTracker now totalGas

  let shrinkLimit = env.cfg.campaignConf.shrinkLimit
  let shrinkingWorkers = mapMaybe getShrinkingWorker tests
        where getShrinkingWorker test = case (test.state, test.workerId) of
                (Large step, Just wid) | step < shrinkLimit -> Just (wid, step, length test.reproducer)
                _                                           -> Nothing
  let shrinkingPart
        | null shrinkingWorkers = ""
        | otherwise = ", shrinking: " <> unwords (map formatWorker shrinkingWorkers)
        where
          formatWorker (wid, step, seqLength) =
            "W" <> show wid <> ":" <> show step <> "/" <> show shrinkLimit <> "(" <> show seqLength <> ")"

  let logicalCoverageSummary =
        if env.cfg.campaignConf.logicalCoverage
          then formatLogicalStatus
                 (mergeLogicalCoverage
                    env.cfg.campaignConf.logicalCoverageMaxReasons
                    (map (.logicalCoverage) states))
          else ""

  clusterPart <- maybe (pure "") (fmap (", " <>) . clusterStatus) env.cluster
  breaksPart <- maybe (pure "") (fmap ((", " <>) . unpack) . atomically . breakSummary) env.breakCollector

  unsure <- length <$> unsureTests env
  rpcPart <- ppRpcWaits env
  errorsPart <- ppErrorCount env
  troubles <- ppTroubles env states

  pure $ "tests: " <> show (length $ filter didFail tests) <> "/" <> show (length tests)
    <> ", fuzzing: " <> show totalCalls <> "/" <> show env.cfg.campaignConf.testLimit
    <> ", values: " <> show ((.value) <$> filter isOptimizationTest tests)
    <> ", cov: " <> show points
    <> ", corpus: " <> corpusSizes
    <> maybe "" (", " <>) (ppFoundryCores env states)
    <> (if unsure == 0 then "" else ", hevm has to confirm: " <> show unsure)
    <> shrinkingPart
    <> ", gas/s: " <> show gasPerSecond
    <> (if null logicalCoverageSummary then "" else ", " <> logicalCoverageSummary)
    <> clusterPart
    <> breaksPart
    <> rpcPart
    <> errorsPart
    <> ppRestarts restarts
    <> troubles
