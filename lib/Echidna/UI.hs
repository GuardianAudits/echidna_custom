{-# LANGUAGE CPP #-}

module Echidna.UI where

import Brick
import Brick.BChan
import Brick.Widgets.Dialog qualified as B
import Control.Concurrent (killThread, threadDelay)
import Control.Exception (AsyncException)
import Control.Monad
import Control.Monad.Catch
import Control.Monad.Reader
import Control.Monad.State.Strict hiding (state)
import Data.ByteString.Lazy qualified as BS
import Data.Functor ((<&>))
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, mapMaybe)
import Data.Sequence ((|>))
import Data.Text (Text, unpack)
import Data.Time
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
import Echidna.Evm2 (resetWorkerMachine)
import Echidna.LogicalCoverage (mergeLogicalCoverage, formatLogicalStatus)
import Echidna.Output.Corpus (saveCorpusEvent)
import Echidna.Output.JSON qualified
import Echidna.Types.Agent (runAgent)
import Echidna.Agent.Fuzzer (FuzzerAgent(..))
import Echidna.Agent.Symbolic (SymbolicAgent(..))
import Echidna.MCP (runStreamableMCPServer)
import Echidna.Onchain (showError)
import Echidna.HevmQueue (hasWaiting, unsureTests, waitingFolder)
import Echidna.Shorten (withThreads)
import Echidna.Prune (startPruning)
import Echidna.SourceAnalysis.Slither (isEmptySlitherInfo)
import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Core (CoreKind(Foundry), coreOf, placeOf, splitAmong)
import Echidna.Types.Coverage (coverageStats)
import Echidna.Types.Test (EchidnaTest(..), TestState(..), didFail, isOptimizationTest, needsShrinking)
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

-- | How often a worker that crashed is started again before it stays dead.
maxWorkerRestarts :: Int
maxWorkerRestarts = 3

-- | Run an action and, when it crashes, run it again, at most so many times. The
-- action gets how many restarts there were before it, the handler the number of the
-- restart that comes now and the reason. 'Left' is the crash after which none was left.
--
-- Asynchronous exceptions are no crashes: somebody wants the thread to end. They
-- go through at once, and so does whatever the handler throws.
runSupervised :: Int -> (Int -> IO a) -> (Int -> SomeException -> IO ()) -> IO (Either SomeException a)
runSupervised restarts act beforeRestart = go 0
  where
  go done = tryAny (act done) >>= \case
    Left e | done < restarts -> do
      beforeRestart (done + 1) e
      go (done + 1)
    result -> pure result

-- | The state of a worker with what it did before its crashes. The first argument
-- is 'logicalCoverageMaxReasons', the second one what it did then.
withEarlier :: Int -> WorkerState -> WorkerState -> WorkerState
withEarlier maxReasons earlier worker = worker
  { ncallseqs = earlier.ncallseqs + worker.ncallseqs
  , ncalls = earlier.ncalls + worker.ncalls
  , totalGas = earlier.totalGas + worker.totalGas
  , usedStarts = Map.unionWith (\(began, found) (began', found') -> (began + began', found + found')) earlier.usedStarts worker.usedStarts
  , beginnings = Map.unionWith (+) earlier.beginnings worker.beginnings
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
  , sampledFunctions = mempty
  , logicalCoverage = initialWorkerState.logicalCoverage
  }

-- | Set up and run an Echidna 'Campaign' and display interactive UI or
-- print non-interactive output in desired format at the end
ui
  :: (MonadCatch m, MonadReader Env m, MonadUnliftIO m)
  => VM Concrete -- ^ Initial VM state
  -> GenDict
  -> [(FilePath, IO (Maybe [Tx]))]
  -> Maybe Text
  -> m [WorkerState]
ui vm dict initialCorpus cliSelectedContract = do
  (env, stopBeside) <- liftIO . flip withThreads vm =<< ask
  local (const env) $ campaign env stopBeside vm dict initialCorpus cliSelectedContract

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

  let spawnWorkers =
        forM (zip corpusChunks [0..(nworkers-1)]) $
          liftIO . uncurry (spawnWorker earlierRef perWorkerTestLimit)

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
      workers <- spawnWorkers

      when conf.mcpConf.enabled $ do
        liftIO $ pushCampaignEvent env (ServerLog ("MCP Server running at http://" ++ unpack conf.mcpConf.host ++ ":" ++ show conf.mcpConf.port ++ "/mcp"))
        void $ liftIO $ forkIO $ runStreamableMCPServer env vm (map snd workers)

      ticker <- liftIO . forkIO . forever $ do
        threadDelay 200_000 -- 200 ms

        now <- getTimestamp
        tests <- traverse readIORef env.testRefs
        states <- workerStates earlierRef workers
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

      states <- workerStates earlierRef workers
      liftIO . putStrLn =<< ppCampaign states

      pure states

    NonInteractive outputFormat -> do
      serverStopVar <- newEmptyMVar

      let forwardEvent ev = do
            msg <- runReaderT (ppLogLine vm ev) env
            putStrLn msg
      -- Attach the log/event forwarder before workers start so early worker
      -- events (like startup logs) are not lost by dupTChan.
      uiEventsForwarderStopVar <- spawnListener forwardEvent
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
            states <- liftIO $ workerStates earlierRef workers
            time <- timePrefix <$> getTimestamp
            line <- statusLine env states lastUpdateRef
            let statusMsg = time <> "[status] " <> line
            putStrLn statusMsg
            hFlush stdout

      when conf.mcpConf.enabled $ do
        liftIO $ pushCampaignEvent env (ServerLog ("MCP Server running at http://" ++ unpack conf.mcpConf.host ++ ":" ++ show conf.mcpConf.port ++ "/mcp"))
        void $ liftIO $ forkIO $ runStreamableMCPServer env vm (map snd workers)

      ticker <- liftIO . forkIO . forever $ do
        threadDelay 3_000_000 -- 3 seconds
        printStatus

      -- wait for all events to be processed
      forM_ [uiEventsForwarderStopVar, corpusSaverStopVar] takeMVar
      liftIO stopBeside

      liftIO $ mapM_ killThread (ticker : pruners)

      -- print final status regardless of the last scheduled update
      liftIO printStatus

      states <- liftIO $ workerStates earlierRef workers

      case outputFormat of
        JSON ->
          liftIO $ BS.putStr =<< Echidna.Output.JSON.encodeCampaign env states
        Text -> do
          liftIO . putStrLn =<< ppCampaign  states
        None ->
          pure ()
      pure states

  where

  spawnWorker earlierRef testLimit corpusChunk workerId = do
    stateRef <- newIORef initialWorkerState
    restartsRef <- newIORef (0 :: Int)
    -- the start files that this worker has not begun yet
    unreadRef <- newIORef corpusChunk
    -- whether the campaign waits for this worker to replay its start files
    awaitedRef <- newIORef $ not $ null corpusChunk
    let
      bus = env.bus
      conf = env.cfg.campaignConf
      workerType = workerIDToType conf workerId
      isFoundry = workerType == FuzzWorker && coreOf conf.cores workerId == Foundry

      -- Microseconds until the time limit, the same one for all restarts. Negative: there is none
      timeLeft began = case env.cfg.uiConf.maxTime of
        Just seconds | seconds >= 0 -> do
          now <- getMonotonicTimeNSec
          pure $ max 0 $ seconds * 1_000_000 - fromIntegral ((now - began) `div` 1_000)
        _ -> pure (-1)

      runWorker began restarts = do
        earlier <- Map.lookup workerId <$> readIORef earlierRef
        -- The core of a foundry worker is a new one that knows no file. The others
        -- find in the corpus what they have replayed, and a file that crashed them
        -- would only do it again.
        unread <- if isFoundry then pure corpusChunk else readIORef unreadRef
        let
          -- the same choices could lead to the same crash. No other worker has this seed
          dict' = dict { defSeed = dict.defSeed + restarts * getNWorkers conf }
          limit = maybe testLimit (\before -> max 0 $ testLimit - before.ncalls) earlier
          corpus = [ (file, modifyIORef' unreadRef (drop 1) >> readTxs) | (file, readTxs) <- unread ]
        timeoutUsecs <- timeLeft began
        timeout timeoutUsecs $ case workerType of
          FuzzWorker -> do
            let agent = FuzzerAgent workerId workerId vm dict' corpus limit stateRef True
            runAgent agent bus env
          SymbolicWorker -> do
            let agent = SymbolicAgent workerId vm dict' initialCorpus cliSelectedContract stateRef
            runAgent agent bus env

      beforeRestart restart e = do
        writeIORef restartsRef restart
        resetWorkerMachine env workerId
        crashed <- readIORef stateRef
        mapM_ killThread crashed.runningThreads
        writeIORef stateRef (withoutCounts crashed) { workerId, runningThreads = [], startFile = Nothing }
        -- without its dictionary, which can be large
        let own = crashed { genDict = emptyDict { defSeed = dict.defSeed + placeOf conf.cores workerId } } :: WorkerState
        atomicModifyIORef' earlierRef $ \earlier ->
          (Map.insertWith (\new old -> withEarlier conf.logicalCoverageMaxReasons old new) workerId own earlier, ())
        countReplay crashed
        pushCampaignEvent env $ Failure $ "worker " <> show workerId <> " crashed (" <> firstLine (showError env e)
          <> "); restarting (" <> show restart <> "/" <> show maxWorkerRestarts <> ")"

      -- An agent that gets start files says itself when they are done. After a crash in
      -- the last one there are none for the next agent, so it is said here. The state is
      -- that before the last call, so this can come once too often: then coverage is
      -- shown a little early. Once too few and it would never be shown.
      countReplay crashed = do
        awaited <- readIORef awaitedRef
        unread <- readIORef unreadRef
        when (awaited && null unread && not isFoundry) $ do
          writeIORef awaitedRef False
          when (isJust crashed.startFile || crashed.ncalls == 0) $
            markInitialCorpusReplayWorkerComplete env.initialCorpusReplayRef

    threadId <- forkIO $ do
      -- TODO: maybe figure this out with forkFinally?
      maybeStopReason <- catches (do
          began <- getMonotonicTimeNSec
          runSupervised maxWorkerRestarts (runWorker began) beforeRestart <&> \case
            Right (Just ()) -> Nothing -- Agent finished and pushed event
            Right Nothing -> Just TimeLimitReached
            Left e -> Just $ Crashed (showError env e)
        )
        [ Handler $ \(e :: AsyncException) -> pure $ Just (Killed (show e))
        , Handler $ \(e :: SomeException)  -> pure $ Just (Crashed (showError env e))
        ]

      case maybeStopReason of
        Just stopReason -> do
          case stopReason of
            Crashed why -> do
              modifyIORef' stateRef $ \worker -> worker { workerId, diedOf = Just $ firstLine why }
              restarts <- readIORef restartsRef
              pushCampaignEvent env $ Failure $ "WARNING: worker " <> show workerId <> " is dead and stays so, it crashed ("
                <> firstLine why <> ") after " <> show restarts <> " of " <> show maxWorkerRestarts <> " restarts"
            _ -> pure ()
          -- When a fuzz worker is interrupted by timeout, tests may not have
          -- finished shrinking. Run a shrink-only pass outside the timeout
          -- using the same agent loop (testLimit=0 means no fuzzing, only shrink).
          -- (See github.com/crytic/echidna/issues/839)
          case stopReason of
            TimeLimitReached | workerType == FuzzWorker -> do
              tests <- traverse readIORef env.testRefs
              waits <- hasWaiting env
              when (waits || any needsShrinking tests) $ void $ do
                -- a state of its own: the agent starts from an empty one, and
                -- the calls and logical coverage of the campaign must stay
                shrinkRef <- newIORef initialWorkerState
                let shrinkAgent = FuzzerAgent workerId workerId vm dict [] 0 shrinkRef False
                runAgent shrinkAgent bus env
            _ -> pure ()
          liftIO $ pushCampaignEvent env (WorkerEvent workerId workerType (WorkerStopped stopReason))
        Nothing -> pure ()

    pure (threadId, stateRef)

  -- | Get a snapshot of all worker states
  workerStates earlierRef workers = do
    earlier <- readIORef earlierRef
    forM (zip [0..] workers) $ \(workerId, (_, stateRef)) ->
      maybe id (withEarlier env.cfg.campaignConf.logicalCoverageMaxReasons) (Map.lookup workerId earlier) <$> readIORef stateRef

-- | When the program is stopped: say where the failures are that hevm has not seen.
noteWaiting :: Env -> IO ()
noteWaiting env = do
  unsure <- length <$> unsureTests env
  when (unsure > 0) $ pushCampaignEvent env $ Failure $
    "stopped before hevm could confirm " <> show unsure <> " failures of evm2, "
      <> maybe "and there is no corpusDir to keep them in" (\dir -> "they are in " <> dir <> "/" <> waitingFolder <> " and run again at the next start") env.cfg.campaignConf.corpusDir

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
  -> [WorkerState]
  -> IORef GasTracker  -- Gas consumption tracking state
  -> IO String
statusLine env states lastUpdateRef = do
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
  rpcPart <- ppRpcWaits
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
    <> troubles
