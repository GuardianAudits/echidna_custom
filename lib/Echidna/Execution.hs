{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}

module Echidna.Execution where

import Control.Concurrent.STM (atomically, modifyTVar', writeTChan)
import Control.DeepSeq (force)
import Control.Monad (filterM, when, unless, forM, forM_, join, void, zipWithM)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Random.Strict (MonadRandom, getRandom, getRandomR)
import Control.Monad.Reader (MonadReader, ReaderT, asks, liftIO, ask, local, runReaderT)
import Control.Monad.State.Strict
  (MonadState(..), StateT(..), evalStateT, execStateT, gets, MonadIO, modify')
import Data.Binary.Get (runGetOrFail)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (IORef, newIORef, readIORef, atomicModifyIORef', modifyIORef', writeIORef)
import System.IO (hPutStrLn, stderr)
import Data.List qualified as List
import Data.Map (Map, (\\))
import Data.Map qualified as Map
import Data.Map.Strict qualified as MapStrict
import Data.Maybe (catMaybes, fromMaybe, isJust, mapMaybe)
import Data.Primitive.PrimVar (atomicReadInt)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector qualified as V

import Data.Text (Text)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTimeNSec)
import System.FilePath (takeFileName)
import UnliftIO.Exception (tryAny)

import EVM (cheatCode)
import EVM.ABI (getAbi, AbiType(AbiAddressType, AbiTupleType), AbiValue(..), abiValueType)
import EVM.Types (Addr, VM(..), VMResult(..), VMType(..), Expr(..), W256)
import EVM.Types qualified as EVM

import Echidna.ABI
import Echidna.Cluster.Breaks (onlyFor, collectBreak, collectFalsified, collectMissed, describeFailure, failedCall)
import Echidna.Cluster.Hooks (finishSequence, isOwnCall)
import Echidna.Events (extractEventValues)
import Echidna.Evm2 (noteCause, noteChecked, slotWritesWithPrevBy, touchedBy)
import Echidna.Exec
import Echidna.FoundBy (noteFound, stillLooks)
import Echidna.HevmQueue (bumpWakeIO, goesBeside, later, testsWithSecond, unsureTests)
import Echidna.LogicalCoverage (updateLogicalCoverage)
import Echidna.Minimize.Replay (compactVM)
import Echidna.Types.Campaign
import Echidna.Types.Cluster (BreakCollector(..), SequenceOrigin(..))
import Echidna.Types.Config
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Core (CoreKind(..), Decide(..), Keep(..), Rules(..), ValuesLive(..), isMedusish, nameOf)
import Echidna.Types.Corpus (Corpus, clearWays, corpusNeededStates, insertCorpus, maxCorpusWeight, medianCorpusWeight)
import Echidna.Types.Coverage (coverageStats)
import Echidna.Types.Feedback (EpochRefreshMode(..), FeedbackConf(..), ShareWeightMode(..), allowHooksFor)
import Echidna.Types.InterWorker (WrappedMessage(..), Message(..), BroadcastMsg(NewCoverageInfo), AgentId(..))
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Types.SavedState (Link(..), SavedState(..), StartPool, addDiverseFrontierState, addFrontierState, addState, stepRefresh)
import Echidna.Types.Signature (FunctionName)
import Echidna.Types.Stored
  ( StoredConf(..), StoredPool, StoredStats(..), countDraw, countWrites, drawStoredValueWith, emptyStoredPool, isEmptyPool
  , maxExtremaPerCore, maxExtremaPerSlot, maxStored, maxTrackedSlotsPerCore, noSlotExtrema, noteStoredPool, stepSlotExtrema )
import Echidna.Types.Test
import Echidna.Test (assertionFailed, checkETest, checkETestWith, compactVMForReport, getResultFromVM, isFalse)
import Echidna.Transaction (removeCallTx, setupTx)
import Echidna.Types.Test qualified as Test
import Echidna.Types.Tx (TxCall(..), Tx(..), TxConf(..), basicTx, getResult)
import Echidna.Types.Worker (WorkerEvent(..))
import Echidna.Unconfirmed (Dispute(..), Run(..), askHevm, keep, keepFirst, runInHevm, whereTheyPart)
import Echidna.Worker (pushWorkerEvent, showTest)

-- | Run all the transaction sequences from the corpus and accumulate campaign
-- state. Can be used to minimize corpus as the final campaign state will
-- contain minimized corpus without sequences that didn't increase the coverage.
replayCorpus
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => m () -- ^ Publish the current worker state
  -> VM Concrete -- ^ VM to start replaying from
  -> [(FilePath, IO (Maybe [Tx]))] -- ^ corpus to replay
  -> m ()
replayCorpus publishState vm = replayCorpusWith vm $ \txSeq -> do
  ref <- asks (.replayedCalls)
  known <- liftIO $ readIORef ref
  let !shared = shareCalls known txSeq
  (_, kept) <- callseqWithStateFlush publishState vm shared True
  when kept $ liftIO $ atomicModifyIORef' ref $ \calls -> (List.foldl' (\have tx -> MapStrict.insertWith (\_ old -> old) tx tx have) calls shared, ())

-- | The same calls, but those that are known already as the objects that are there. Workers
-- of deep kinds save their sequences with the whole way from setUp, so most calls of a
-- corpus stand in many files, and each file that is read makes them anew.
shareCalls :: Map Tx Tx -> [Tx] -> [Tx]
shareCalls known txs = force [ Map.findWithDefault tx tx known | tx <- txs ]

-- | 'replayCorpus' with another way to run a sequence
replayCorpusWith
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete -> ([Tx] -> m ()) -> [(FilePath, IO (Maybe [Tx]))] -> m ()
replayCorpusWith vm replay txSeqs =
  forM_ (zip [1..] txSeqs) $ \(i, (path, readTxs)) -> let file = takeFileName path in liftIO readTxs >>= \case
    Nothing -> pushWorkerEvent (Log ("Not a readable transaction sequence, skipped: " <> file))
    Just txSeq -> do
      let maybeFaultyTx =
            List.find (\tx -> LitAddr tx.dst `notElem` Map.keys vm.env.contracts) $
              List.filter (\case Tx { call = NoCall } -> False; _ -> True) txSeq
      case maybeFaultyTx of
        Nothing -> do
          modify' $ \worker -> worker { startFile = Just path }
          replay txSeq
          modify' $ \worker -> worker { startFile = Nothing }
          pushWorkerEvent (TxSequenceReplayed file i (length txSeqs))
        Just faultyTx ->
          pushWorkerEvent (TxSequenceReplayFailed file faultyTx)

-- | Runs a transaction sequence and checks if any test got falsified or can be
-- minimized. Stores any useful data in the campaign state if coverage increased.
-- Returns resulting VM, as well as whether any new coverage was found.
callseq
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete
  -> [Tx]
  -> Bool
  -> m (VM Concrete, Bool)
callseq = callseqWithStateFlush (pure ())

callseqWithStateFlush
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => m ()
  -> VM Concrete
  -> [Tx]
  -> Bool
  -> m (VM Concrete, Bool)
callseqWithStateFlush publishState vm txSeq isReplaying =
  callseqFrom (if isReplaying then StartupCorpus else Generated) publishState vm txSeq

-- | Who runs a sequence of this origin and what it is, as it stands in the log.
describeOrigin :: WorkerState -> SequenceOrigin -> Text
describeOrigin worker origin = T.pack $ nameOf worker.core <> " worker, " <> case origin of
  StartupCorpus -> "replaying " <> fromMaybe "the start corpus" worker.startFile
  FromHub _ -> "replaying a sequence of another shard"
  _ -> "new sequence"

-- | 'callseqWithStateFlush' for a sequence of the given origin. The origin only
-- matters in a cluster, where it decides who gets credit for new coverage.
callseqFrom
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => SequenceOrigin
  -> m ()
  -> VM Concrete
  -> [Tx]
  -> m (VM Concrete, Bool)
callseqFrom origin publishState vm txSeq = callseqDeciding origin publishState vm (pure . Just <$> txSeq)

-- | 'callseqFrom' for calls that are chosen one by one: each action gives a
-- call, right before that call runs, or 'Nothing' when the sequence is over.
callseqDeciding
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => SequenceOrigin
  -> m ()
  -> VM Concrete
  -> [m (Maybe Tx)]
  -> m (VM Concrete, Bool)
callseqDeciding origin publishState vm = callseqWith Nothing origin publishState vm

-- | What is different in the run of a core, or in one that begins at a saved state.
data CoreRun = CoreRun
  { from      :: Maybe SavedState
    -- ^ Where it begins, if not at the state after setUp
  , atEnd     :: Maybe (VM Concrete -> IO ())
    -- ^ Wants to see the VM at the end of each call, before a revert is undone
  , afterCall :: Tx -> (VMResult Concrete, VM Concrete) -> IO ()
  , timeLeft  :: IO (W256, W256)
    -- ^ Seconds and blocks that the last call moved on before it reverted. The next call
    -- waits so much longer, and the invariants are asked at that time
  }

-- | For a sequence that only begins somewhere else, if it does
beginningAt :: Maybe SavedState -> CoreRun
beginningAt from = CoreRun { from, atEnd = Nothing, afterCall = \_ _ -> pure (), timeLeft = pure (0, 0) }

-- | 'callseqDeciding', also for the runs of a core. They can begin at a state
-- that an earlier run left. Wherever the sequence is kept, checked or reported,
-- it is the whole one from the state after setUp; the counters take only the
-- calls made here.
callseqWith
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => Maybe CoreRun
  -> SequenceOrigin
  -> m ()
  -> VM Concrete -- ^ after setUp
  -> [m (Maybe Tx)]
  -> m (VM Concrete, Bool)
callseqWith coreRun origin publishState vm choices = do
  env <- ask
  -- First, we figure out whether we need to execute with or without coverage
  -- optimization and gas info, and pick our execution function appropriately
  let
    conf = env.cfg.campaignConf
    feedback = conf.feedback
    coverageEnabled = conf.coverageEnabled
  -- the logs of the last call from before its revert was undone, which have the
  -- reason of a failed assertion
  logsRef <- liftIO $ newIORef []
  let
    keepLogs vmi = let !callLogs = vmi.logs in writeIORef logsRef callLogs
    optC = case (keepLogs <$ env.breakCollector, coreRun >>= (.atEnd)) of
      (Nothing, Nothing) -> execTxOptC
      (a, b) -> execTxOptCObserving $ \vmi -> forM_ a ($ vmi) >> forM_ b ($ vmi)
    execFunc = case origin of
      -- keep the state before the last call, to check what that call reaches
      FromHub beforeLast -> \vmi tx -> liftIO (writeIORef beforeLast (Just vmi)) >> optC vmi tx
      _ | coverageEnabled -> optC
        | otherwise -> execTx
    isReplaying = case origin of StartupCorpus -> True; _ -> False
  unless (null conf.cores) $ modify' $ \worker -> worker { nowRunning = Just $ describeOrigin worker origin }

  -- Run each call sequentially. This gives us the result of each call
  -- and the new state
  let vm0 = resetTxTransientState vm
      saved = coreRun >>= (.from)
      start = maybe vm0 (resetTxTransientState . (.state)) saved
      before = foldMap (reverse . (.calls)) saved
      stateOf = saved >>= (.leftBy)
      way = foldMap (.way) saved
      -- the corpus of a deep worker is for the calls after a state of the pool, the file has all
      afterStart = if isJust stateOf then drop (length before) else id
  modify' $ \worker -> worker { beganAt = stateOf, storedValues = maybe emptyStoredPool (.storedValues) saved }
  -- in a cluster it matters which calls found something, and each failed
  -- assertion counts
  foundRef <- liftIO $ newIORef (length before, [])
  -- the calls so far, the last one first
  ranRef <- liftIO $ newIORef $ reverse before
  -- with 'UpToFinding' the calls up to the last one that found something
  keptRef <- liftIO $ newIORef []
  findStateRef <- liftIO $ newIORef Nothing
  realNewRef <- liftIO $ newIORef False
  breakStateRef <- liftIO $ newIORef Nothing
  extremumRef <- liftIO $ newIORef False
  rules <- gets (.rules)
  dictBefore <- gets (.genDict)
  -- the background thread starts from the states before the calls that found something
  let keepsStates = isJust env.cluster
  coreKind <- gets (.core)
  let
    allowHooks = allowHooksFor feedback (isJust env.starts) coreKind
    watched vmi tx = do
      (r, new) <- foundNew $ execFunc vmi tx
      (ix, _) <- liftIO $ readIORef foundRef
      let !stateBefore = if new && keepsStates then Just $! compactVM vmi else Nothing
      liftIO $ modifyIORef' foundRef $ \(_, found) -> (ix + 1, if new then (ix, stateBefore) : found else found)
      callLogs <- liftIO $ readIORef logsRef
      ran <- liftIO $ readIORef ranRef
      forM_ env.breakCollector $ \collector -> do
        how <- gets (.nowRunning)
        collectBreak collector how vm0 callLogs (reverse ran) tx (snd r)
      pure r
  -- With evm2, every so many sequences one is run in hevm as well, and some of
  -- the first worker's early ones, so that a wrong engine shows soon.
  nth <- (+ 1) <$> gets (.ncallseqs)
  workerId <- gets (.workerId)
  let checked = case env.evm2 of
        Just evm2 | conf.engine == FastEvm && turnOfHevm conf workerId nth -> Just evm2
        _ -> Nothing
  endsRef <- liftIO $ newIORef []
  let
    run vmi tx = do
      liftIO $ modifyIORef' ranRef (tx :)
      (r, new) <- foundNew $ maybe execFunc (const watched) env.breakCollector vmi tx
      when (rules.decide == CallByCall) $ learn $ valuesOfCall env rules dictBefore vmi tx r
      when (isJust env.starts) noteStored
      touchedNow <- if allowHooks && (conf.activeContracts || feedback.interactionNovelty || feedback.storageExtrema) then noteTouched else pure []
      interacted <- if allowHooks && feedback.interactionNovelty && not isReplaying then checkInteraction tx touchedNow else pure False
      extremumHit <- if allowHooks && feedback.storageExtrema && not isReplaying && not (null touchedNow) then checkStorageExtrema else pure False
      when extremumHit $ liftIO $ writeIORef extremumRef True
      when new $ liftIO $ writeIORef realNewRef True
      let new' = new || interacted || extremumHit
      when (new' && conf.activeContracts) $ do
        callsAt <- liftIO $ reverse <$> readIORef ranRef
        valsAt <- gets (.storedValues)
        liftIO $ writeIORef findStateRef $ Just (callsAt, valsAt, snd r)
      when (rules.keep == UpToFinding && new' && maybe True (\cluster -> isReplaying || isOwnCall cluster tx) env.cluster) $ do
        calls <- liftIO $ reverse <$> readIORef ranRef
        keepSequenceFrom way $ afterStart calls
        liftIO $ writeIORef keptRef calls
      r <$ liftIO (forM_ coreRun $ \core -> core.afterCall tx r)
    -- keeps how each call ended, for the comparison
    kept vmi tx = do
      r <- run vmi tx
      liftIO $ modifyIORef' endsRef (r :)
      pure r
  disputed <- liftIO $ newIORef mempty
  let ownDisputes e = e { evm2 = (\evm2 -> evm2 { disputed }) <$> e.evm2 } :: Env
  -- a sequence of the corpus runs whole: what it reached before, it has to reach again
  let endAtFailure = rules.endAtFailure && not isReplaying
  -- a new failure is also progress for the refresh of the pool
  let onNewBreak callsAt vmAt = when ((feedback.swarmOnBreak || feedback.epochRefresh /= RefreshOff) && not isReplaying && not (null callsAt)) $ do
        valsAt <- gets (.storedValues)
        liftIO $ writeIORef breakStateRef $ Just (callsAt, valsAt, vmAt)
  (results, vm', eventDiffs) <- local ownDisputes $ evalSeqWithBreak onNewBreak publishState endAtFailure vm0 (start, before)
    (if isJust checked then kept else run) (maybe (pure (0, 0)) (.timeLeft) coreRun) choices
  let made = fst <$> results
      ran = before <> made
  disputes <- liftIO $ readIORef disputed
  forM_ env.evm2 $ \evm2 -> if
    | isJust checked -> do
        ends <- liftIO $ reverse <$> readIORef endsRef
        kind <- gets (.core)
        beside kind Nothing $ checkInHevm evm2 vm0 before made $ Just $ Run ends Nothing
    | not (null disputes) -> checkInHevm evm2 vm0 before made Nothing
    | otherwise -> pure ()
  forM_ env.breakCollector $ \collector -> liftIO $ atomically $ modifyTVar' collector.executed (+ length made)

  -- Update sample stats for any tracked functions. Off the hot path when
  -- no functions are sampled (the common case).
  sampled <- gets (.sampledFunctions)
  unless (Map.null sampled) $ do
    rTypes <- gets (.genDict.rTypes)
    modify' $ \ws ->
      ws { sampledFunctions = updateSampleStats rTypes sampled results }

  -- Record per-SolCall logical coverage. Explicit WorkerState update avoids
  -- clashing with CampaignConf's logicalCoverage field.
  when conf.logicalCoverage $ do
    current <- gets (.logicalCoverage)
    updated <- updateLogicalCoverage conf.logicalCoverageMaxReasons vm' results current
    let setWorkerLogicalCoverage :: WorkerState -> WorkerState
        setWorkerLogicalCoverage workerState =
          workerState { logicalCoverage = updated }
    modify' setWorkerLogicalCoverage

  -- If there is new coverage, add the transaction list to the corpus
  newCoverage <- gets (.newCoverage)
  intoCorpus <- case env.cluster of
    Nothing -> pure newCoverage
    Just cluster -> liftIO $ do
      (_, found) <- readIORef foundRef
      finishSequence cluster origin [ (ix, stateBefore) | (ix, Just stateBefore) <- found ] before made
  when intoCorpus $ do
    kind <- gets (.core)
    inCorpus <- case rules.keep of
      AllCalls -> ran <$ keepSequenceFrom way (afterStart ran)
      UpToFinding -> liftIO $ readIORef keptRef
    values <- gets (.storedValues)
    savedAt <- if conf.activeContracts then liftIO (readIORef findStateRef) else pure Nothing
    let (startCalls, startVals, startVm) = fromMaybe (ran, values, vm') savedAt
    gotExtremum <- liftIO $ readIORef extremumRef
    if gotExtremum
      then liftIO $ leaveDiverseFrontierStart env kind way startCalls startVals startVm
      else liftIO $ leaveStart env kind way startCalls startVals startVm
    (points, numCodehashes) <- liftIO $ coverageStats env.coveragePoints env.coverageRefInit env.coverageRefRuntime
    realNew <- liftIO $ readIORef realNewRef
    nseqs <- gets (.ncallseqs)
    when (realNew && feedback.crossShareCoverage && not isReplaying && nseqs > 500) $ do
      isGlobalNew <- liftIO $ atomicModifyIORef' env.lastSharedPoints $ \prev ->
        if points > prev then (points, True) else (prev, False)
      when isGlobalNew $ do
        liftIO $ leaveDiverseFrontierStart env kind way startCalls startVals startVm
        liftIO $ shareWith env False (filter (/= kind) deepKinds) way $ afterStart inCorpus
    newSize <- liftIO $ totalCorpusSize env
    edges <- liftIO $ atomicReadInt env.coverageEdgePoints
    foundHow <- gets (.nowRunning)
    pushWorkerEvent NewCoverage { points
                                , numCodehashes
                                , edges
                                , corpusSize = newSize
                                , transactions = inCorpus
                                , foundHow
                                }

    -- Broadcast new coverage to other agents (e.g. Symbolic)
    liftIO $ atomically $ writeTChan env.bus (WrappedMessage (FuzzerId workerId) (Broadcast (NewCoverageInfo points inCorpus isReplaying)))

  -- Whenever a test fails for the first time, share that exact state & sequence across deep cores
  -- so all workers immediately swarm the bug-producing state for sibling bugs.
  brokeState <- liftIO $ readIORef breakStateRef
  when (allowHooks && feedback.swarmOnBreak) $ forM_ brokeState $ \(bCalls, bVals, bVm) -> liftIO $ do
    leaveFrontierStart env coreKind way bCalls bVals bVm
    shareWith env True deepKinds way $ afterStart bCalls

  -- Soft stagnation epoch refresh: if 900s (15 min) pass, or epochRefreshSeqs sequences, with no
  -- new test failure and <500 new instructions, refresh StartPool and slotExtrema to escape
  -- converged state basins while keeping coverage bitmaps, found bugs, corpus, seenInteractions,
  -- and learned dictionaries intact. What of the pool stays says 'epochRefresh'.
  when (feedback.epochRefresh /= RefreshOff && not isReplaying) $ forM_ env.starts $ \starts -> do
    nseqsNow <- gets (.ncallseqs)
    let brokeNew = isJust brokeState
    -- a number of sequences has to count each one, for the clock a look now and then is enough
    when (brokeNew || isJust feedback.epochRefreshSeqs || nseqsNow `mod` 128 == 0) $ do
      ptsNow <- liftIO $ atomicReadInt env.coveragePoints
      -- at least 1: a 0 in 'staleSinceSec' means that it was never set, and the clock can start at boot
      nowSec <- liftIO $ max 1 . fromIntegral . (`div` 1_000_000_000) <$> getMonotonicTimeNSec
      -- evaluated only when a partial refresh begins. Whether one does is not known before the
      -- pool changes: the sequences of other workers count too
      corpora <- liftIO $ traverse (readIORef . corpusFor env) deepKinds
      let needed = Set.unions $ corpusNeededStates <$> corpora
      doRefresh <- liftIO $ atomicModifyIORef' starts $
        stepRefresh feedback.epochRefresh needed feedback.epochRefreshSeqs brokeNew nowSec ptsNow
      forM_ doRefresh $ \epochN -> liftIO $ do
        when (feedback.epochRefresh == RefreshLegacy) $ forM_ deepKinds $ \kind ->
          atomicModifyIORef' (corpusFor env kind) $ \corpus -> (clearWays corpus, ())
        atomicModifyIORef' env.slotExtrema $ const (MapStrict.empty, ())
        hPutStrLn stderr $ "[EpochRefresh #" <> show epochN <> "] " <> maybe "900s" (\n -> show n <> " sequences") feedback.epochRefreshSeqs
          <> " stale at " <> show ptsNow <> " instr; refreshed StartPool & extrema (corpus ways " <> waysAfter feedback.epochRefresh <> ")"

  -- Unless it was done after each call, we now try to parse the return values as
  -- solidity constants, and add them to 'GenDict', together with the new addresses
  when (rules.decide == SequenceFirst) $
    learn $ Map.unionsWith Set.union
      [returnValues results dictBefore.rTypes, eventDiffs, newAddresses vm vm']
  when (rules.valuesLive == OneSequence) $
    modify' $ \workerState -> workerState { genDict = dictBefore { activeAddrs = workerState.genDict.activeAddrs } }

  -- Evaluated here: a count that nobody reads until the end would keep the state of the
  -- worker after each sequence, with its dictionary
  let !foundNow = fromEnum newCoverage
      add (a, b) (c, d) = let { !began = a + c; !found = b + d } in (began, found)
  modify' $ \workerState ->
    -- Update the worker state
    workerState
      { -- Reset the new coverage flag
        newCoverage = False
      , usedStarts = maybe id (\kind -> MapStrict.insertWith add kind (1, foundNow)) stateOf workerState.usedStarts
        -- Keep track of the number of calls to `callseq`
      , ncallseqs = workerState.ncallseqs + 1
      }

  pure (resetTxTransientState vm', newCoverage)
  where
  waysAfter :: EpochRefreshMode -> String
  waysAfter = \case
    RefreshLegacy  -> "cleared"
    RefreshPartial -> "kept, with their states"
    _              -> "kept"

-- | The kinds that get what others found, whether the campaign has workers of them or not
deepKinds :: [CoreKind]
deepKinds = [EchidnaDeep, MedusishDeep]

-- | Put calls into the corpora of other kinds, with the way to the state where they begin.
shareWith
  :: Env
  -> Bool -- ^ Whether a test failed after them for the first time
  -> [CoreKind] -> [Link] -> [Tx] -> IO ()
shareWith env isBreakSwarm kinds way calls = unless (null calls) $ forM_ kinds $ \kind ->
  when (kind == Echidna || Map.member kind env.otherCorpora) $ do
    let !evaluated = force calls
        weightIn = computeShareWeight env.cfg.campaignConf.feedback.shareWeight isBreakSwarm
    atomicModifyIORef' (corpusFor env kind) $ \corpus -> (insertCorpus (weightIn corpus) evaluated way corpus, ())

-- | The weight of a sequence that comes into this corpus from another kind of worker, which
-- counts its sequences by itself. With 'ShareMedian' it is never more than the highest one
-- there, so many shared sequences cannot drive the weights up, whatever they are.
computeShareWeight
  :: ShareWeightMode
  -> Bool -- ^ Whether a test failed after it for the first time
  -> Corpus -> Int
computeShareWeight mode isBreakSwarm corpus = fromMaybe 1 $ do
  highest <- maxCorpusWeight corpus
  median <- medianCorpusWeight corpus
  pure $ case mode of
    ShareMaxPlusOne -> highest + 1
    ShareMedian | isBreakSwarm -> max 1 $ min highest (2 * median)
                | otherwise -> max 1 median

-- | Append values to the dictionary of the worker, if it makes calls with it
learn :: MonadState WorkerState m => Map AbiType (Set AbiValue) -> m ()
learn values = gets fillsDictionary >>= \fills -> when fills $ do
  let !additions = force values
  modify' $ \workerState ->
    let !updatedDict = learnValues additions workerState.genDict
    in workerState { genDict = updatedDict }

-- | What a worker that learns after every call takes from one: the values it
-- returned, the contracts it made, and with 'learnEvents' those of its events.
valuesOfCall
  :: Env -> Rules -> GenDict -> VM Concrete -> Tx -> (VMResult Concrete, VM Concrete)
  -> Map AbiType (Set AbiValue)
valuesOfCall env rules dict vm tx (result, vm') = Map.unionsWith Set.union $
  [returnValues [(tx, result)] dict.rTypes]
  <> [newAddresses vm vm' | Map.size vm'.env.contracts > Map.size vm.env.contracts]
  <> [eventValues env dict vm vm' | rules.learnEvents]

-- | The addresses that are not present in the old VM
newAddresses :: VM Concrete -> VM Concrete -> Map AbiType (Set AbiValue)
newAddresses vm vm' =
  Map.singleton AbiAddressType $ Set.fromList $ AbiAddress . forceAddr <$> Map.keys (vm'.env.contracts \\ vm.env.contracts)

-- | Values from the events of a call. Those of a reverted call stay out of the
-- dictionary.
eventValues :: Env -> GenDict -> VM Concrete -> VM Concrete -> Map AbiType (Set AbiValue)
eventValues env dict vm vm' = case vm'.result of
  Just (VMFailure _) -> Map.empty
  _ -> extractEventValues env.dapp (isUseful dict) (vm { logs = [] }) vm'

-- | Given a list of transactions and a return typing rule, checks whether we
-- know the return type for each function called. If yes, try to parse the
-- return value as a value of that type. Returns a 'GenDict' style Map.
returnValues
  :: [(Tx, VMResult Concrete)]
  -> (FunctionName -> Maybe AbiType)
  -> Map AbiType (Set AbiValue)
returnValues txResults returnTypeOf =
  Map.unionsWith Set.union . mapMaybe extractValues $ txResults
  where
    extractValues (tx, result) = case result of
      VMSuccess (ConcreteBuf buf) -> do
        fname <- case tx.call of
          SolCall (fname, _) -> Just fname
          _ -> Nothing
        type' <- returnTypeOf fname
        case runGetOrFail (getAbi type') (LBS.fromStrict buf) of
          Right (_, _, abiValue) ->
            if isTuple type'
              then Just $ Map.fromListWith Set.union
                    [ (abiValueType val, Set.singleton val)
                    | val <- filter (/= AbiAddress (forceAddr cheatCode)) $ V.toList $ getTupleVector abiValue
                    ]
              else if abiValue /= AbiAddress (forceAddr cheatCode)
                then Just $ Map.singleton type' (Set.singleton abiValue)
                else Nothing
          _ -> Nothing
      _ -> Nothing

    isTuple (AbiTupleType _) = True
    isTuple _ = False
    getTupleVector (AbiTuple ts) = ts
    getTupleVector _ = error "Not a tuple!"

-- | Run something and say whether it found new coverage. Afterwards the
-- worker's flag also stands for what was found before.
foundNew :: MonadState WorkerState m => m a -> m (a, Bool)
foundNew action = do
  earlier <- gets (.newCoverage)
  modify' $ \ws -> ws { newCoverage = False }
  result <- action
  new <- gets (.newCoverage)
  modify' $ \ws -> ws { newCoverage = earlier || new }
  pure (result, new)

-- | Whether the sequence with this number of a worker runs in hevm as well.
turnOfHevm :: CampaignConf -> Int -> Int -> Bool
turnOfHevm conf workerId nth = conf.engineCheck > 0 && (nth `mod` conf.engineCheck == 0 || early)
  where early = workerId == 0 && nth `elem` [2, 10, 100]

-- | Add calls to the corpus of this worker's kind. Their weight there is the
-- number of the sequence that this worker runs.
keepSequence :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => [Tx] -> m ()
keepSequence = keepSequenceFrom []

-- | The same for calls after a state of the pool, with the way there.
keepSequenceFrom :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => [Link] -> [Tx] -> m ()
keepSequenceFrom _ [] = pure ()
keepSequenceFrom way txs = do
  env <- ask
  core <- gets (.core)
  ncallseqs <- gets (.ncallseqs)
  -- An entry that is not evaluated keeps much more in memory than its calls.
  -- Only the new one can be, so the time does not grow with the corpus.
  let !weight = ncallseqs + 1
      !calls = force txs
  liftIO $ atomicModifyIORef' (corpusFor env core) $ \corpus -> (insertCorpus weight calls way corpus, ())

-- | Remember what the last call wrote to the storage. Calls that hevm made are left out.
noteStored :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => m ()
noteStored = asks (.evm2) >>= mapM_ (\evm2 -> do
  slot <- gets (.covSlot)
  writes <- liftIO $ slotWritesWithPrevBy evm2 slot
  countStored $ countWrites writes
  -- Not by the rules of this worker: its states are for workers of deep kinds, whatever left
  -- them, and only these read the values. A foundry worker would put all into one list
  byWriteKind <- asks (.cfg.campaignConf.stored.byWriteKind)
  unless (null writes) $ modify' $ \worker ->
    (worker { storedValues = noteStoredPool byWriteKind maxStored [ (old, new) | (_, _, old, new) <- writes ] worker.storedValues } :: WorkerState))

-- | Change the counters of stored numbers, if this worker has them.
countStored :: MonadState WorkerState m => (StoredStats -> StoredStats) -> m ()
countStored count = gets (.storedStats) >>= mapM_ (\before ->
  let !stats = count before in modify' $ \worker -> (worker { storedStats = Just stats } :: WorkerState))

-- | Remember which contracts the last non-reverting call wrote storage to.
noteTouched :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => m [Addr]
noteTouched = asks (.evm2) >>= \case
  Nothing -> pure []
  Just evm2 -> do
    slot <- gets (.covSlot)
    touched <- liftIO $ touchedBy evm2 slot
    let clean = [ a | a <- touched, a /= forceAddr cheatCode ]
        addrs = AbiAddress <$> clean
    unless (null addrs) $ modify' $ \worker ->
      (worker { genDict = noteActiveAddrs addrs worker.genDict } :: WorkerState)
    pure clean

maxSeenInteractions :: Int
maxSeenInteractions = 256

maxInteractionsPerFn :: Int
maxInteractionsPerFn = 16

-- | The addresses in an argument, also inside of arrays and structs
extractCallAddrs :: AbiValue -> [Addr]
extractCallAddrs = \case
  AbiAddress a        -> [a]
  AbiArray _ _ vs     -> concatMap extractCallAddrs vs
  AbiArrayDynamic _ vs -> concatMap extractCallAddrs vs
  AbiTuple vs         -> concatMap extractCallAddrs vs
  _                   -> []

-- | What of these calls of a function with active contracts as arguments was not seen yet for
-- this kind of worker, added to what was seen as far as there is room, and whether that is any.
stepInteraction
  :: CoreKind -> FunctionName -> [Addr]
  -> Set (CoreKind, FunctionName, Addr) -> (Set (CoreKind, FunctionName, Addr), Bool)
stepInteraction core name targets seen
  | forCore >= maxSeenInteractions || null picked = (seen, False)
  | otherwise = (Set.union seen (Set.fromList picked), True)
  where
  -- how many there are for this kind, and of these for this function
  (forCore, forFn) = Set.foldl' count (0, 0) seen
  count :: (Int, Int) -> (CoreKind, FunctionName, Addr) -> (Int, Int)
  count (!ofCore, !ofFn) (k, n, _)
    | k /= core = (ofCore, ofFn)
    | n == name = (ofCore + 1, ofFn + 1)
    | otherwise = (ofCore + 1, ofFn)
  fresh = [ (core, name, a) | a <- List.nub targets, (core, name, a) `Set.notMember` seen ]
  picked = take (max 0 $ min (maxSeenInteractions - forCore) (maxInteractionsPerFn - forFn)) fresh

-- | Treat the first storage-writing call of a function targeting a live, initial deployed
-- contract as a novel interaction (bounded globally and per function), recording it in
-- wholeCalls and marking newCoverage so the sequence and state are kept.
checkInteraction :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => Tx -> [Addr] -> m Bool
checkInteraction _ [] = pure False
checkInteraction tx _ = case tx.call of
  SolCall c@(name, args) -> do
    core <- gets (.core)
    dict <- gets (.genDict)
    let active = dict.activeAddrs
        targets = [ a | a <- concatMap extractCallAddrs args, AbiAddress a `elem` active ]
    if null targets then pure False else do
      ref <- asks (.seenInteractions)
      added <- liftIO $ atomicModifyIORef' ref $ stepInteraction core name targets
      when added $ do
        sharedRef <- asks (.sharedWholeCalls)
        liftIO $ atomicModifyIORef' sharedRef $ \s ->
          if Set.size s >= maxSeenInteractions then (s, ()) else (Set.insert c s, ())
        modify' $ \ws ->
          let dict' = if fillsDictionary ws then gaddCalls (Set.singleton c) ws.genDict else ws.genDict
          in ws { newCoverage = True, genDict = dict' }
      pure added
  _ -> pure False

-- | Treat a non-reverting storage write that pushes an already-tracked slot to a strictly new
-- global min or max bit-bucket (including exact 0) as novel, so coverage-blind gradual state
-- drift (e.g. capped rebases, repeated partial drains, compounding indices) keeps chaining.
checkStorageExtrema :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => m Bool
checkStorageExtrema = asks (.evm2) >>= \case
  Nothing -> pure False
  Just evm2 -> do
    nseqs <- gets (.ncallseqs)
    if nseqs <= 50 then pure False else do
      slot <- gets (.covSlot)
      writes <- liftIO $ slotWritesWithPrevBy evm2 slot
      if null writes then pure False else do
        core <- gets (.core)
        byWriteKind <- gets (.rules.storedByWriteKind)
        ref <- asks (.slotExtrema)
        -- All workers share the reference. With the budget spent nothing can count until the
        -- next refresh, which also forgets the slots, so none of them has to change it
        spent <- liftIO $ maybe False ((>= maxExtremaPerCore) . snd) . MapStrict.lookup core <$> readIORef ref
        if spent then False <$ countStored (\stats -> stats { extremaBudgetHits = stats.extremaBudgetHits + 1 }) else do
          hit <- liftIO $ atomicModifyIORef' ref $ \extrema ->
            let (new, found) = stepSlotExtrema byWriteKind maxTrackedSlotsPerCore maxExtremaPerSlot maxExtremaPerCore
                  (MapStrict.findWithDefault noSlotExtrema core extrema) writes
            in (MapStrict.insert core new extrema, found)
          when hit $ modify' $ \ws -> ws { newCoverage = True }
          pure hit

-- | Put a value that stands in the storage into a new call right before it runs, now and
-- then: some calls need a number that an earlier one worked out, and no event or returned
-- value tells it. One place that has room for the value gets it, see 'injectStoredValue'.
-- Other workers than those with the rule throw no dice for it.
withStoredValue :: (MonadRandom m, MonadState WorkerState m) => Tx -> m Tx
withStoredValue tx = do
  rules <- gets (.rules)
  pool <- gets (.storedValues)
  activeOn <- gets (.genDict.activeContracts)
  case tx.call of
    SolCall (name, arguments)
      | rules.storedShare <= 0 -> pure tx
      | isEmptyPool pool -> tx <$ countStored (\stats -> stats { drawsEmpty = stats.drawsEmpty + 1 })
      | otherwise -> do
          now <- (< rules.storedShare) <$> getRandom
          drawn <- if now then drawStoredValueWith activeOn pool else pure Nothing
          case drawn of
            Nothing -> pure tx
            Just (value, wasUpdated) -> do
              changed <- injectStoredValue rules.storedInStructs value arguments
              countStored $ countDraw pool wasUpdated (isJust changed)
              pure $ maybe tx (\new -> tx { call = SolCall (name, new) } :: Tx) changed
    _ -> pure tx

-- | The arguments with this value in one place that has room for it, or 'Nothing' when none has.
--
-- Without structs that is one of the unsigned arguments, or if there is none an element of an
-- array with a fixed length of at most 8.
--
-- With structs (the flag) one argument is drawn first, a number or a struct that has room
-- somewhere, then a part of it, and so on down to a number. So a struct with many fields
-- counts as much as one plain number beside it. As before an array is only taken when there
-- is no such argument, now also one with a length of its own.
injectStoredValue :: MonadRandom m => Bool -> W256 -> [AbiValue] -> m (Maybe [AbiValue])
injectStoredValue False value arguments
  | not (null single) = do
      place <- pick single
      pure $ Just [ if at == place then filled argument else argument | (at, argument) <- zip [0 ..] arguments ]
  | not (null elements) = do
      (place, index) <- pick elements
      pure $ Just [ if at == place then filledAt index argument else argument | (at, argument) <- zip [0 ..] arguments ]
  | otherwise = pure Nothing
  where
  single = [ place | (place, AbiUInt size _) <- zip [0 :: Int ..] arguments, fitsUInt size value ]
  elements =
    [ (place, index)
    | (place, AbiArray len _ vs) <- zip [0 :: Int ..] arguments
    , len <= maxStoredInArray
    , (index, AbiUInt size _) <- zip [0 :: Int ..] (V.toList vs)
    , fitsUInt size value
    ]
  filled = \case
    AbiUInt size _ -> AbiUInt size (fromIntegral value)
    other -> other
  filledAt index = \case
    AbiArray len t vs -> AbiArray len t $ V.imap (\at v -> if at == index then filled v else v) vs
    other -> other
injectStoredValue True value arguments
  | not (null plain) = into plain
  | not (null arrays) = into arrays
  | otherwise = pure Nothing
  where
  plain = withRoom $ \case AbiUInt _ _ -> True; AbiTuple _ -> True; _ -> False
  arrays = withRoom $ \case
    AbiArray len _ _ -> len <= maxStoredInArray
    AbiArrayDynamic _ vs -> V.length vs <= maxStoredInArray
    _ -> False
  -- each argument has all nodes for itself: a big one does not hide those after it
  withRoom wanted =
    [ place | (place, argument) <- zip [0 :: Int ..] arguments, wanted argument
    , fst $ lookForRoom value maxStoredDepth maxStoredNodes argument ]
  into places = do
    place <- pick places
    Just <$> mapM (\(at, argument) -> if at == place then descend maxStoredDepth argument else pure argument) (zip [0 ..] arguments)
  descend depth node = case node of
    AbiUInt size _       -> pure $ AbiUInt size (fromIntegral value)
    AbiTuple vs          -> AbiTuple <$> within (depth - 1) (partsOf node) vs
    AbiArray len t vs    -> AbiArray len t <$> within (depth - 1) (partsOf node) vs
    AbiArrayDynamic t vs -> AbiArrayDynamic t <$> within (depth - 1) (partsOf node) vs
    _                    -> pure node
  within depth parts vs = case partsWithRoom value depth parts of
    -- never so here: 'lookForRoom' found a place among these parts, with one node less for them
    [] -> pure vs
    places -> do
      place <- pick places
      V.imapM (\at v -> if at == place then descend depth v else pure v) vs

-- | One of these, which must not be none.
pick :: MonadRandom m => [a] -> m a
pick xs = (xs !!) <$> getRandomR (0, length xs - 1)

-- | Whether an unsigned number of so many bits can be this value. A bigger one is never cut,
-- or a small argument that selects something would get meaningless numbers.
fitsUInt :: Int -> W256 -> Bool
fitsUInt size value = size >= 256 || (size > 0 && value < 2 ^ size)

-- | So many structs and arrays can be around a number that gets a stored value
maxStoredDepth :: Int
maxStoredDepth = 4

-- | So many values, with structs and arrays, are looked at in one argument. The other limits
-- alone would allow 65,536 numbers.
maxStoredNodes :: Int
maxStoredNodes = 256

maxStoredInTuple :: Int
maxStoredInTuple = 32

maxStoredInArray :: Int
maxStoredInArray = 8

-- | The parts of a struct or an array that can get a stored value
partsOf :: AbiValue -> [AbiValue]
partsOf = \case
  AbiTuple vs          -> V.toList $ V.take maxStoredInTuple vs
  AbiArray _ _ vs      -> V.toList $ V.take maxStoredInArray vs
  AbiArrayDynamic _ vs -> V.toList $ V.take maxStoredInArray vs
  _                    -> []

-- | Whether a number in this value has room for the first argument, and how many nodes are
-- left. It may look at so many, and into so many structs and arrays inside each other.
lookForRoom :: W256 -> Int -> Int -> AbiValue -> (Bool, Int)
lookForRoom value = look
  where
  look depth nodes node
    | nodes <= 0 = (False, 0)
    | AbiUInt size _ <- node = (fitsUInt size value, nodes - 1)
    | depth <= 0 = (False, nodes - 1)
    | otherwise = anyOf (depth - 1) (nodes - 1) (partsOf node)
  anyOf _ nodes [] = (False, nodes)
  anyOf depth nodes (part : parts) = case look depth nodes part of
    (False, left) -> anyOf depth left parts
    found -> found

-- | Which of these parts have room, as far as the nodes for all of them together go.
partsWithRoom :: W256 -> Int -> [AbiValue] -> [Int]
partsWithRoom value depth = go maxStoredNodes . zip [0 ..]
  where
  go _ [] = []
  go nodes ((at, part) : parts)
    | nodes <= 0 = []
    | otherwise = case lookForRoom value depth nodes part of
        (True, left) -> at : go left parts
        (False, left) -> go left parts

-- | Let the workers of 'isDeep' kinds begin at the state that these calls led to from setUp
-- on, the first of them by this way through the pool.
leaveStart :: Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveStart = leaveStartWith addState

leaveFrontierStart :: Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveFrontierStart = leaveStartWith addFrontierState

leaveDiverseFrontierStart :: Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveDiverseFrontierStart = leaveStartWith addDiverseFrontierState

leaveStartWith
  :: (Int -> [Tx] -> SavedState -> StartPool -> StartPool)
  -> Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveStartWith addFn env kind way txs storedValues vm = forM_ env.starts $ \starts ->
  -- with the calls after it no sequence is longer than those of foundry workers
  when (length txs <= 4 * env.cfg.campaignConf.seqLen) $ do
    -- evaluated, or the pool would keep the worker and the results of the calls
    let !end = compactVM vm
        !calls = List.foldl' (\led !tx -> tx : led) [] txs
        !leftBy = Just $! kind
        !since = force $ drop (sum $ length . (.callsTo) <$> way) txs
    atomicModifyIORef' starts $ \pool ->
      (addFn env.cfg.campaignConf.startsKept since SavedState { state = end, calls, leftBy, storedValues, way, lastUse = 0 } pool, ())

-- | Run a sequence of evm2 in hevm as well. Where the engines differ hevm is
-- right, so a test that fails there has failed, even if evm2 does not see it.
-- The run in evm2, if it is given, is compared call by call. If it began at a
-- saved state, hevm runs the calls that lead there too.
checkInHevm
  :: (MonadIO m, MonadThrow m, MonadReader Env m, MonadState WorkerState m)
  => Evm2 -> VM Concrete
  -> [Tx] -- ^ the calls that led to the saved state
  -> [Tx] -- ^ those of the run
  -> Maybe Run -> m ()
checkInHevm evm2 vm0 before made fast = do
  env <- ask
  hevm <- liftIO $ runInHevm env vm0 txs
  let afterSaved = hevm { ends = drop (length before) hevm.ends }
      difference = fast >>= \run -> whereTheyPart made run afterSaved
  when (isJust fast) $ liftIO $ noteChecked evm2 difference
  -- the state before the first call, and that after each one
  missed <- concat <$> zipWithM failuresInHevm (List.inits txs) (vm0 : map snd hevm.ends)
  -- a test that got better values is named once, with the call of the best
  let cause | null missed = "a sequence of evm2 ends differently in hevm" <> if null before then "" else ", it began at a saved state"
            | otherwise = "hevm fails, evm2 does not: " <> List.intercalate ", "
                [ name <> " after call " <> show n | (name, n) <- Map.toList $ Map.fromList missed ]
  unless (null missed) $ liftIO $ noteCause evm2 cause
  when (isJust difference || not (null missed)) $ liftIO $
    -- without its run evm2 runs the whole sequence again for the note
    keep env evm2 Dispute { cause, says = [], vm0, txs, hevm, fast = if null before then fast else Nothing }
  where
  txs = before <> made

-- | The tests that are still open and fail in this state of hevm, with the
-- number of calls before it. They count as failed from here on, and so do new breaks.
failuresInHevm
  :: (MonadIO m, MonadThrow m, MonadReader Env m, MonadState WorkerState m)
  => [Tx] -> VM Concrete -> m [(String, Int)]
failuresInHevm txs vm = do
  env <- ask
  let lastCall = if null txs then Nothing else Just (last txs).call
  -- evm2 did find these, and their own sequences wait for hevm
  unsure <- liftIO $ unsureTests env
  tests <- forM (filter (`notElem` unsure) env.testRefs) $ \ref -> liftIO (readIORef ref) >>= \test ->
    if not (isOpen test) || otherFunction lastCall test then pure Nothing else do
      answer <- liftIO $ tryAny $ runReaderT (checkETest test vm) env
      -- another worker can have found a failure while hevm ran
      now <- liftIO $ readIORef ref
      case answer of
        Right (value, vm') | isOpen now -> do
          changed <- recordAnswer txs ref now vm value vm'
          pure $ if changed then Just (show test.testType) else Nothing
        _ -> pure Nothing
  breaks <- forM (if null txs then Nothing else env.breakCollector) $ \collector -> do
    how <- gets (.nowRunning)
    collectMissed collector how txs vm
  pure [ (name, length txs) | name <- catMaybes (tests <> [join breaks]) ]

-- | Apply a sequence of tx results to the sampling map, updating call
-- counts, revert summaries, and return-value min/max for each tracked
-- function. Functions not in the input map are ignored. The per-event
-- algebra lives in 'applySampleEvent' (pure, unit-tested separately).
updateSampleStats
  :: (FunctionName -> Maybe AbiType)
  -- ^ Return-type lookup, typically @workerState.genDict.rTypes@.
  -> Map Text SampleStats
  -> [(Tx, VMResult Concrete)]
  -> Map Text SampleStats
updateSampleStats returnTypeOf = List.foldl' applyOne
  where
    applyOne acc (tx, vmResult) = case tx.call of
      SolCall (fname, args) ->
        let !sig = encodeSig (fname, map abiValueType args)
        in case Map.lookup sig acc of
             Nothing    -> acc
             Just stats ->
               let decoded = case (vmResult, returnTypeOf fname) of
                     (VMSuccess (ConcreteBuf buf), Just typ) ->
                       case runGetOrFail (getAbi typ) (LBS.fromStrict buf) of
                         Right (_, _, v) -> Just v
                         _               -> Nothing
                     _ -> Nothing
                   !stats' = applySampleEvent (getResult vmResult) decoded fname args stats
               in Map.insert sig stats' acc
      _ -> acc

-- | Execute a transaction, capturing the PC and codehash of each instruction
-- executed, saving the transaction if it finds new coverage.
execTxOptC
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m, MonadThrow m)
  => VM Concrete -> Tx
  -> m (VMResult Concrete, VM Concrete)
execTxOptC = execTxOptCObserving (const $ pure ())

-- | 'execTxOptC' that shows the VM like 'execTxForWorker'.
execTxOptCObserving
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m, MonadThrow m)
  => (VM Concrete -> IO ())
  -> VM Concrete -> Tx
  -> m (VMResult Concrete, VM Concrete)
execTxOptCObserving observe vm tx = do
  env <- ask
  slot <- gets (.covSlot)
  ((res, grew), vm') <- runStateT (execTxForWorker observe (env.coverageSlots V.! slot) tx) (resetTxTransientState vm)
  let vm'' = clearTxBookkeeping vm'
  when grew $ do
    modify' $ \workerState ->
      let
        dict' = case tx.call of
          SolCall c | fillsDictionary workerState -> gaddCalls (Set.singleton c) workerState.genDict
          _ -> workerState.genDict
      in workerState { newCoverage = True, genDict = dict' }
  pure (res, vm'')

-- | Given an initial 'VM' state and a way to run transactions, evaluate a list
-- of transactions, constantly checking if we've solved any tests. Each action
-- of the list gives a transaction and is run right before that transaction.
evalSeq
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => m () -- ^ Publish the current worker state
  -> Bool -- ^ Whether the sequence ends where a test fails that never did for this kind of worker
  -> VM Concrete -- ^ after setUp
  -> (VM Concrete, [Tx]) -- ^ Where the sequence begins, and the calls that led there
  -> (VM Concrete -> Tx -> m (result, VM Concrete))
  -> IO (W256, W256) -- ^ 'timeLeft'
  -> [m (Maybe Tx)]
  -> m ([(Tx, result)], VM Concrete, Map AbiType (Set AbiValue))
evalSeq = evalSeqWithBreak (\_ _ -> pure ())

evalSeqWithBreak
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => ([Tx] -> VM Concrete -> m ()) -- ^ Called when a test fails for the first time
  -> m () -- ^ Publish the current worker state
  -> Bool -- ^ Whether the sequence ends where a test fails that never did for this kind of worker
  -> VM Concrete -- ^ after setUp
  -> (VM Concrete, [Tx]) -- ^ Where the sequence begins, and the calls that led there
  -> (VM Concrete -> Tx -> m (result, VM Concrete))
  -> IO (W256, W256) -- ^ 'timeLeft'
  -> [m (Maybe Tx)]
  -> m ([(Tx, result)], VM Concrete, Map AbiType (Set AbiValue))
evalSeqWithBreak onBreak publishState endAtFailure vm0 (start, before) execFunc timeLeft = go 0 start (reverse before) Map.empty where
  go made vm executedSoFar eventDiffs choices = do
    -- NOTE: we do reverse here because we build up this list by prepending,
    -- see the last line of this function.
    let lastCall = case executedSoFar of { tx : _ -> Just tx.call; [] -> Nothing }
    dapp <- asks (.dapp)
    -- Nearly always no assertion failed. Then nobody asks what function it was,
    -- and the arguments of a call that a core chose are not even decoded.
    let calm = not (null executedSoFar) && not (assertionFailed dapp vm)
        cannotFail test = case test.testType of
          AssertionTest OnAssertion _ _ | calm -> True
          _ -> otherFunction lastCall test
        -- an invariant that was asked and has failed: as a call it does not fail by a revert
        asCall test = case test.testType of
          AssertionTest OnAssertionOrRevert signature addr -> test { testType = AssertionTest OnAssertion signature addr }
          _ -> test
    failedInCall <- forTests $ \testRef test ->
      if cannotFail $ asCall test then pure False else updateOpenTest vm0 vm (reverse executedSoFar) testRef $ asCall test
    interval <- gets (.rules.invariants)
    -- Where a sequence begins they were asked when that state was made. Foundry asks
    -- there only once for each worker, crates/evm/evm/src/executors/invariant/mod.rs
    first <- gets ((== 0) . (.ncallseqs))
    let due = maybe False (\n -> n > 0 && made `mod` n == 0 && (made > 0 || first)) interval
        -- a call that reverted changes only the time. Foundry:
        -- crates/evm/evm/src/executors/invariant/result.rs, can_continue
        asBefore = interval == Just 1 && case (executedSoFar, vm.result) of
          (tx : _, Just (VMFailure _)) -> tx.delay == (0, 0)
          _ -> False
    -- before the next call is chosen: a core that chose one waits for its end
    left <- if isJust interval && made > 0 then liftIO timeLeft else pure (0, 0)
    let askNow
          | left /= (0, 0) = askLater left vm executedSoFar
          | asBefore = pure False
          | otherwise = askInvariants vm0 vm executedSoFar
    failedWhenAsked <- if due then askNow else pure False
    when (or failedInCall || failedWhenAsked) $ onBreak (reverse executedSoFar) vm
    modify' $ \workerState -> workerState { ncalls = workerState.ncalls + 1 }
    publishState
    chosen <- if endAtFailure && (or failedInCall || failedWhenAsked) then pure Nothing else maybe (pure Nothing) fst (List.uncons choices)
    case chosen of
      Nothing -> do
        endFailed <- if isJust interval && not due then askNow else pure False
        when endFailed $ onBreak (reverse executedSoFar) vm
        pure ([], resetTxTransientState vm, eventDiffs)
      Just tx -> do
        (result, vm') <- execFunc vm tx
        env <- ask
        dict <- gets (.genDict)
        rules <- gets (.rules)
        let
          atEnd = rules.learnEvents && rules.decide == SequenceFirst
          !txEventDiffs = if atEnd then force $ eventValues env dict vm vm' else Map.empty
          !eventDiffs' = MapStrict.unionWith Set.union txEventDiffs eventDiffs
        modify' $ \workerState -> workerState { totalGas = workerState.totalGas + fromIntegral (vm'.burned - vm.burned) }
        -- NOTE: we don't use the intermediate VMs, just the last one. If any of
        -- the intermediate VMs are needed, they can be put next to the result
        -- of each transaction - `m ([(Tx, result, VM)])`
        (remaining, vm'', eventDiffs'') <- go (made + 1 :: Int) vm' (tx:executedSoFar) eventDiffs' (drop 1 choices)
        pure ((tx, result) : remaining, vm'', eventDiffs'')

  -- Ask at the time that a reverted call left. The failing sequence ends with a wait
  -- then, which nobody counts as a call.
  askLater _ _ [] = pure False
  askLater wait vm soFar@(reverted : _) = do
    let waiting = (removeCallTx reverted) { delay = wait } :: Tx
    then' <- liftIO $ execStateT (setupTx waiting) vm
    askInvariants vm0 then' (waiting : soFar)

-- | See if one of the invariants fails in this state, for a worker with the rule
-- 'invariants'. The call changes nothing and nobody counts it, but it is the
-- last one of the failing sequence. Those that this kind of worker saw fail are not asked.
-- Says whether one fails that this kind never saw fail.
askInvariants
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete -- ^ after setUp
  -> VM Concrete
  -> [Tx] -- ^ the calls that led there, the last one first
  -> m Bool
askInvariants vm0 vm soFar = do
  env <- ask
  slot <- gets (.covSlot)
  origin <- gets (.nowRunning)
  how <- gets (failsOn env.cfg.campaignConf . (.core))
  invariantRefs <- gets (invariantsOf env . (.core))
  enough <- liftIO $ testsWithSecond env
  kind <- gets (.core)
  tests <- liftIO $ filterM (\(ref, _, test) -> if isOpen test && ref `notElem` enough then pure True else stillLooks env kind ref)
    =<< sequence [ (ref, calldata,) <$> readIORef ref | (ref, calldata) <- invariantRefs ]
  let asked = Map.fromListWith (flip (<>))
        [ (addr, [(calldata, (signature, ref, test))]) | (ref, calldata, test@EchidnaTest { testType = AssertionTest failsBy signature addr }) <- tests, failsBy /= OnRevert ]
      holds answer = how /= OnRevertOrFalse || not (isFalse answer)
  fmap (or . concat) $ forM (Map.toList asked) $ \(addr, invariants) -> do
    returned <- execQuestions (env.coverageSlots V.! slot) vm (env.cfg.testConf.testSender addr) addr (fst <$> invariants)
    -- the others may have failed
    forM [ invariant | ((_, invariant), answer) <- zip invariants returned, not (any holds answer) ] $ \(signature@(name, _), testRef, before) -> do
      let question = basicTx name [] (env.cfg.testConf.testSender addr) addr env.cfg.txConf.txGas (0, 0)
          whole = reverse $ question : soFar
          test = before { testType = AssertionTest how signature addr }
      (_, after) <- execQuestion (env.coverageSlots V.! slot) vm question
      firstTime <- updateOpenTest vm0 after whole testRef test
      -- a property can also fail by an assertion, and that has a test of its own
      when (how == OnRevertOrFalse) $ void $ forTests $ \ref assertion ->
        when (assertion.testType == AssertionTest OnAssertion signature addr) $ void $ updateOpenTest vm0 after whole ref assertion
      when (isOpen test) $ forM_ env.breakCollector $ \collector -> collectBreak (onlyFor test collector) origin vm0 after.logs whole question after
      pure firstTime

-- | What of an invariant is a failure for a worker of this kind.
failsOn :: CampaignConf -> CoreKind -> FailsOn
failsOn conf = \case
  kind | isMedusish kind -> OnRevertOrFalse
  _ | conf.foundryInvariantReverts -> OnAssertionOrRevert
    | otherwise -> OnAssertion

-- | The test for the assertions of one function cannot fail after a call of a
-- function with another name. Saying so here saves every such test a hash of
-- its signature after every call, which was most of the time of a cheap call
-- in a contract with many functions.
-- A property of Medusa fails only when it is asked, whatever was called.
otherFunction :: Maybe TxCall -> EchidnaTest -> Bool
otherFunction _ EchidnaTest { testType = AssertionTest OnRevertOrFalse _ _ } = True
otherFunction (Just (SolCall (called, _))) test
  | AssertionTest OnAssertion (name, _) _ <- test.testType = called /= name
otherFunction _ _ = False

forTests
  :: (MonadIO m, MonadReader Env m)
  => (IORef EchidnaTest -> EchidnaTest -> m a)
  -> m [a]
forTests f = do
  testRefs <- asks (.testRefs)
  forM testRefs $ \testRef -> liftIO (readIORef testRef) >>= f testRef

-- | Write what a worker made of a test, unless the test has changed hands since
-- the worker read it. That can be long ago: it may have asked hevm in between.
-- So a failure belongs to the first worker that found it, and only that one
-- shrinks it. 'False' when nothing was written.
replaceTest :: IORef EchidnaTest -> EchidnaTest -> EchidnaTest -> IO Bool
replaceTest testRef before after = atomicModifyIORef' testRef $ \now ->
  if stillMine now then (after, True) else (now, False)
  where
  stillMine now
    | isOpen before = isOpen now && not (now.value `isBetterThan` after.value)
    | otherwise = now.workerId == before.workerId
  isBetterThan (IntValue x) (IntValue y) = x > y
  isBetterThan _ _ = False

-- | Update tests based on the return value from the given function.
-- Nothing skips the update.
updateTests
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => (EchidnaTest -> m (Maybe EchidnaTest))
  -> m ()
updateTests f = void $ forTests $ \testRef test ->
  f test >>= mapM_ (liftIO . replaceTest testRef test)

findFailedTests
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => m [EchidnaTest]
findFailedTests = do
  testRefs <- asks (.testRefs)
  tests <- liftIO $ traverse readIORef testRefs
  pure $ filter didFail tests

-- | Update an open test after checking if it is falsified by the 'reproducer'. When it
-- is not open any more, or has failures enough that wait for hevm, a kind of worker
-- that did not meet the failure yet still looks, but that changes nothing in the test.
updateOpenTest
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete -- ^ VM before the potential reproducer
  -> VM Concrete -- ^ VM after applying potential reproducer
  -> [Tx] -- ^ potential reproducer
  -> IORef EchidnaTest
  -> EchidnaTest -- ^ what was in there
  -> m Bool -- ^ Whether it fails, in evm2, for the first time for this kind of worker
updateOpenTest vm0 fastVm reproducer testRef test = do
  env <- ask
  kind <- gets (.core)
  wanted <- if isOpen test then liftIO $ (testRef `notElem`) <$> testsWithSecond env else pure False
  looks <- if wanted || isOptimizationTest test then pure wanted else liftIO $ stillLooks env kind testRef
  if not looks then pure False else do
    slot <- gets (.covSlot)
    (value, vm') <- checkETestWith (execQuestion (env.coverageSlots V.! slot)) test fastVm
    firstTime <- if value == BoolValue False then get >>= liftIO . noteFound env testRef else pure False
    when wanted $ case env.evm2 of
      Just evm2 | value == BoolValue False -> do
        waits <- liftIO $ (testRef `elem`) <$> unsureTests env
        when (goesBeside env kind && not waits) $ pushWorkerEvent $ Log $
          "Test " <> T.unpack (showTest test) <> " fails in evm2, hevm checks the " <> show (length reproducer) <> " calls"
        -- the text now, so that no state of the EVM waits with it
        let !fastSays = force $ says env value vm'
        beside kind (Just (testRef, test, reproducer)) $ confirm (goesBeside env kind) evm2 value fastSays
      -- a better value has to be known before the next one is compared with it
      Just evm2 | IntValue _ <- value, better value -> beside Echidna Nothing $ confirm False evm2 value (says env value vm')
      _ -> void $ recordAnswer reproducer testRef test fastVm value vm'
    pure firstTime
  where
  -- What evm2 found counts only when hevm ends the whole sequence the same way.
  confirm alone evm2 value fastSays = do
    env <- ask
    (hevm, answer) <- liftIO $ askHevm env vm0 reproducer $ \vm -> (vm,) <$> checkETest test vm
    let dispute hevmSays = do
          liftIO $ keepFirst env evm2 Dispute
            { cause = "hevm does not confirm the failure of " <> show test.testType
            , says = ["evm2: " <> fastSays, "hevm: " <> hevmSays], vm0, txs = reproducer, hevm, fast = Nothing }
          -- a worker that waited does this at the end of its sequence
          when alone $ checkInHevm evm2 vm0 [] reproducer Nothing
    case answer of
      Left why -> dispute why
      Right (vm, (value', vm'')) -> do
        unless (value' == value) $ dispute (says env value' vm'')
        void $ recordAnswer reproducer testRef test vm value' vm''
  says env v end = "value " <> show v <> ", " <> describeFailure (failedCall env.dapp end.logs end)
  better value = case (value, test.value) of
    (IntValue new, IntValue old) -> new > old
    _ -> True

-- | Let hevm do something of which a worker of this kind needs no answer, beside
-- the worker if 'goesBeside' says so, see 'later'.
beside
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => CoreKind -> Maybe (IORef EchidnaTest, EchidnaTest, [Tx]) -> StateT WorkerState (ReaderT Env IO) () -> m ()
beside kind failure work = do
  env <- ask
  worker <- get
  liftIO $ later env kind failure $ runReaderT (evalStateT work worker) env

-- | What the answer of an open test changes: a failure or a better value. It is
-- told once, by the worker that was first. 'False' when nothing changed.
recordAnswer
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => [Tx] -- ^ potential reproducer
  -> IORef EchidnaTest
  -> EchidnaTest
  -> VM Concrete -- ^ VM after the reproducer
  -> TestValue
  -> VM Concrete -- ^ VM after the check
  -> m Bool
recordAnswer reproducer testRef test vm testValue vm' = do
  foundHow <- gets (.nowRunning)
  let
    result = getResultFromVM vm'
    record test' tell = do
      first <- liftIO $ replaceTest testRef test test'
      first <$ when first tell
  case testValue of
    BoolValue False -> do
      workerId <- Just <$> gets (.workerId)
      let test' = test { Test.state = Large 0
                       , reproducer
                       , vm = Just (compactVMForReport vm)
                       , result
                       , workerId
                       , foundHow
                       }
      record test' $ do
        ask >>= liftIO . bumpWakeIO
        pushWorkerEvent (TestFalsified (test' { Test.vm = Nothing }))
        asks (.breakCollector) >>= mapM_ (\collector -> collectFalsified collector vm test')

    IntValue value' | value' > value -> do
      let test' = test { reproducer
                       , value = IntValue value'
                       , vm = Just (compactVMForReport vm)
                       , result
                       , foundHow
                       }
      record test' $ pushWorkerEvent (TestOptimized (test' { Test.vm = Nothing }))
      where
      value =
        case test.value of
          IntValue x -> x
          -- TODO: fix this with proper types
          _ -> error "Invalid type of value for optimization"

    _ ->
      -- no luck with fuzzing this time
      pure False
