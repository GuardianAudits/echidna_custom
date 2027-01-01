{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE MultiWayIf #-}

module Echidna.Agent.Fuzzer where

import Control.Applicative ((<|>))
import Control.Concurrent.STM (atomically, tryReadTChan, dupTChan, putTMVar)
import Control.Exception (finally)
import Control.Monad (forM, foldM, replicateM, void, forM_, unless, when)
import Control.Monad.Reader (runReaderT, liftIO, asks, MonadReader, ask)
import Control.Monad.State.Strict (runStateT, get, gets, modify', MonadState)
import Control.Monad.Random.Strict (evalRandT, MonadRandom, getRandom, getRandomR)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.IO.Class (MonadIO)
import System.Random (mkStdGen)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.IORef (IORef, newIORef, writeIORef, readIORef, atomicModifyIORef')
import Data.Functor ((<&>))
import Data.Map (Map)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map as Map
import qualified Data.Map.Strict as MapStrict
import Data.Maybe (isJust, mapMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (getCurrentDirectory)

import Echidna.Output.Source (saveLcovHook)
import EVM.Dapp (DappInfo(..))
import EVM.Format (showTraceTree)
import EVM.Types (VM(..), VMType(Concrete), Expr(..), EType(..), Contract)
import qualified EVM.Types as EVM

import EVM.ABI (AbiType(AbiAddressType), AbiValue(..))
import Echidna.ABI (GenDict(..), dictFor, forceActiveAddrs, gaddCalls, maxActiveAddrs, noteActiveAddrs, withAddresses)
import Echidna.Cluster.Hooks (countShrink)
import Echidna.Cluster.Worker (clusterStep)
import Echidna.Events (extractEvents)
import Echidna.Evm2 (handInCounts)
import Echidna.Exec (execTx)
import Echidna.Execution (replayCorpus, replayCorpusWith, beginningAt, callseqWith, callseqWithStateFlush, leaveStartWith, updateTests, withStoredValue)
import Echidna.Foundry (FoundryCore, importSequence, shareOf, withCore)
import Echidna.FoundryBatch (setUpRuns)
import Echidna.FoundryRuns (foundryRun, foundryTurn, noteNumbers)
import Echidna.UI.Report (ppTx)
import Echidna.Mutator.Corpus (getCorpusMutationWith, selectEntry, selectEntryByRank, selectEntryHybrid, selectEntryUniform, seqMutatorsStateless, seqMutatorsStateful, seqMutatorsStatefulActive, fromConsts)
import Echidna.Mutator.Medusish (Slot(..), inNewBlock, medusishBaseActive, medusishBaseWith)
import Echidna.HevmQueue (isShortenedLater, noteWaiting)
import Echidna.Shorten (allFuzzersDone, markWorkerFinished, waitUntilDoneFor)
import Echidna.Shrink (shrinkTest)
import Echidna.Transaction (changeTx, genTx, genTxFromPrototype)
import Echidna.Types.Random (rElem)
import qualified Data.List.NonEmpty as NE
import Echidna.Types.Agent
import Echidna.LogicalCoverage.Types (emptyLogicalCoverage)
import Echidna.Types.Cluster (SequenceOrigin(..))
import Echidna.Types.Campaign (CoreNumbers(..), fillsDictionary, WorkerState(..), CampaignConf(..), emptySampleStats, maxSampledFunctions, rulesFor, strategyFor)
import Echidna.Types.Config (Env(..), EConfig(..), corpusFor, initialCorpusReplayComplete, markInitialCorpusReplayWorkerComplete)
import Echidna.Types.Core (Build(..), Choose(..), CoreKind(..), Decide(..), Rules(..), coreOf, isDeep, isMedusish, nameOf, placeOf)
import Echidna.Types.Corpus (Corpus)
import Echidna.Types.Feedback (CorpusSelectionMode(..), EpochRefreshMode(..), FeedbackConf(..), Strategy(..))
import Echidna.Types.InterWorker (AgentId(..), Bus, WrappedMessage(..), Message(..), FuzzerCmd(..))
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Types.SavedState (Beginning(..), Link(..), Revival(..), SavedState(..), StartPool(..), emptyPool, nearest, reviveState, reviveWithin, useState)
import Echidna.Types.Stored (emptyStoredPool)
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), isOpen, isOptimizationTest)
import Echidna.Types.Tx (Tx, TxResult(..), getResult)
import Echidna.Types.Worker (WorkerEvent(..), WorkerType(..), CampaignEvent(..), WorkerStopReason(..))
import qualified Echidna.Types.Worker as Worker
import Echidna.Types.World (MedusaFunctions(..), World(..))
import Echidna.Worker (pushWorkerEvent, pushCampaignEvent)

data FuzzerAgent = FuzzerAgent
  { fuzzerId :: Int
  , covSlot :: Int
    -- ^ Index of this agent's coverage slot in 'Env.coverageSlots'
  , initialVm :: VM Concrete
  , initialDict :: GenDict
  , initialCorpus :: [(FilePath, IO (Maybe [Tx]))]
  , testLimit :: Int
  , stateRef :: IORef WorkerState
  , emitStopEvent :: Bool
  }

instance Show FuzzerAgent where
  show agent = "FuzzerAgent { fuzzerId = " ++ show agent.fuzzerId ++ " }"

instance Agent FuzzerAgent where
  getAgentId agent = FuzzerId agent.fuzzerId

  runAgent agent bus env = runFuzzerAgent (markReplayed env) agent bus env

-- | One worker less whose start files the campaign waits for.
markReplayed :: Env -> IO ()
markReplayed env = do
  markInitialCorpusReplayWorkerComplete env.initialCorpusReplayRef
  done <- initialCorpusReplayComplete env.initialCorpusReplayRef
  when done $ writeIORef env.replayedCalls mempty

-- | 'runAgent' with another way to say that the start files are done. A worker that
-- comes back after a crash can replay them again, and must not be counted again.
runFuzzerAgent :: IO () -> FuzzerAgent -> Bus -> Env -> IO ()
runFuzzerAgent replayDone agent bus env = do
  let workerId = agent.fuzzerId
      vm = agent.initialVm
      dict = agent.initialDict
      corpus = agent.initialCorpus
      limit = agent.testLimit
      ref = agent.stateRef
      core = coreOf env.cfg.campaignConf.cores workerId

      -- not the number among all workers: so workers of a kind choose at random as
      -- they would without the other kinds, and a campaign can be compared with both
      effectiveSeed = dict.defSeed + placeOf env.cfg.campaignConf.cores workerId
      rules = rulesFor env.cfg.campaignConf core
      effectiveGenDict = dictFor rules dict { defSeed = effectiveSeed }

      initialState = WorkerState
        { workerId
        , covSlot = agent.covSlot
        , genDict = effectiveGenDict
        , core
        , rules
        , coreNumbers = Nothing
        , startFile = Nothing
        , diedOf = Nothing
        , nowRunning = Nothing
        , beganAt = Nothing
        , usedStarts = mempty
        , beginnings = mempty
        , storedValues = emptyStoredPool
        , storedStats = if env.storedStatsEnabled then Just mempty else Nothing
        , newCoverage = False
        , ncallseqs = 0
        , ncalls = 0
        , totalGas = 0
        , runningThreads = []
        , prioritizedSequences = []
        , sampledFunctions = Map.empty
        , logicalCoverage = emptyLogicalCoverage
        }

  -- Callback to update the IORef with the current state
  let callback = get >>= liftIO . writeIORef ref

  -- However the campaign ends, its last hit counts are in before anyone
  -- hears that this worker stopped.
  (reason, _) <- (`finally` handInCounts env agent.covSlot) $
         withFoundry core $ \foundry ->
         flip evalRandT (mkStdGen effectiveSeed) $
         flip runReaderT env $
           flip runStateT initialState $ do
             liftIO $ pushCampaignEvent env (WorkerEvent workerId FuzzWorker (Worker.Log ("Starting FuzzerAgent " ++ show workerId)))
             -- not again when it only comes back to shrink
             when (agent.emitStopEvent && rules.choose == MedusaChoice && core `notElem` map (coreOf env.cfg.campaignConf.cores) [0 .. workerId - 1]) $
               liftIO $ sayFunctions env core workerId
             callback
             forM_ foundry noteNumbers
             maybe (replayCorpus callback vm) (replayAsRuns callback vm) foundry corpus
             unless (null corpus) $ liftIO replayDone
             workerChan <- liftIO $ atomically $ dupTChan bus
             fuzzerLoop foundry callback vm limit agent.emitStopEvent workerChan

  when agent.emitStopEvent $
    liftIO $ pushCampaignEvent env (WorkerEvent workerId FuzzWorker (WorkerStopped reason))

  return ()
  where
  -- a worker that only shrinks needs no core
  withFoundry Foundry | agent.testLimit > 0 = \act -> withCore env agent.fuzzerId agent.initialVm agent.initialDict.defSeed $ \core -> do
    setUpRuns env agent.initialVm core
    act (Just core)
  withFoundry _ = ($ Nothing)

-- | Who misses a failure looks here first.
sayFunctions :: Env -> CoreKind -> Int -> IO ()
sayFunctions env core workerId = do
  let functions = env.world.medusaFunctions
      say what signatures = unless (Set.null signatures) $ pushCampaignEvent env $ WorkerEvent workerId FuzzWorker $ Worker.Log $
        nameOf core <> " workers " <> what <> ": " <> T.unpack (T.intercalate ", " $ fst <$> Set.toList signatures)
  say "do not call (for test* see callTestFunctions)" functions.leftOut
  say "ask after every call" functions.properties

fuzzerLoop
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => Maybe FoundryCore
  -> m () -- ^ Callback
  -> VM Concrete
  -> Int -- ^ Test limit
  -> Bool -- ^ Whether it helps the others at the end. One that only shrinks does that later
  -> Bus
  -> m WorkerStopReason
fuzzerLoop foundry callback vm testLimit helps bus = do
  -- Check for messages
  -- TODO: Properly handle messages. For now we just check if we should stop?
  -- But runAgent doesn't return until done.

  -- We can peek the bus. But standard fuzzer might be busy.
  -- Maybe check bus every N iterations?

  lastSyncedRef <- liftIO $ newIORef (0 :: Int)
  run lastSyncedRef
  where
  run lastSyncedRef = do
    checkMessages

    env <- ask
    let testRefs = env.testRefs
    tests <- liftIO $ traverse readIORef testRefs
    CampaignConf{stopOnFail, shrinkLimit} <- asks (.cfg.campaignConf)
    ncalls <- gets (.ncalls)
    workerId <- gets (.workerId)

    let
      final test =
        case test.state of
          Solved   -> True
          Failed _ -> True
          _        -> False

      closeOptimizationTest test =
        case test.testType of
          OptimizationTest _ _ | isOpen test ->
            test { state = Large 0
                 , workerId = Just workerId
                 }
          _ -> test

    if | stopOnFail && any final tests ->
         liftIO (markWorkerFinished env workerId) >> callback >> pure FastFailed

       -- we shrink first before going back to fuzzing
       | any (toShrink env workerId shrinkLimit) tests ->
         shrinkTests vm >> callback >> run lastSyncedRef

       -- no shrinking work, fuzz
       | (null tests || any isOpen tests) && ncalls < testLimit ->
         fuzz lastSyncedRef >> callback >> run lastSyncedRef

       -- NOTE: this is a hack which forces shrinking of optimization tests
       -- after test limit is reached
       | ncalls >= testLimit && any (\t -> isOpen t && isOptimizationTest t) tests -> do
         liftIO $ forM_ testRefs $ \testRef ->
            atomicModifyIORef' testRef (\test -> (closeOptimizationTest test, ()))
         callback >> run lastSyncedRef

       -- no more work to do, means we reached the test limit, exit
       | otherwise -> do
         core <- gets (.core)
         liftIO $ do
           markWorkerFinished env workerId
           -- an echidna worker has shortened its own failures and leaves the rest to the other
           -- kinds. But these go after a while when it still fuzzes, so the last one stays
           lastOne <- allFuzzersDone env
           when (helps && (core /= Echidna || lastOne)) $ do
             void $ waitUntilDoneFor workerId env.cfg.campaignConf.shrinkTimeout env vm
             -- while others fuzz, what waits is not left behind
             ended <- allFuzzersDone env
             when ended $ noteWaiting env
         callback >> pure TestLimitReached

  fuzz lastSyncedRef = case foundry of
    Nothing -> fuzzAsEchidna lastSyncedRef
    Just core -> do
      ran <- foundryTurn callback vm core testLimit
      unless ran (fuzzAsEchidna lastSyncedRef)

  -- What other shards found is replayed by the echidna workers of a shard, see
  -- 'Echidna.Config.checkCores'. A medusish worker does the same there as elsewhere.
  fuzzAsEchidna lastSyncedRef = ((,) <$> gets (.core) <*> asks (.cluster)) >>= \case
    (kind, Just cluster) | not (isMedusish kind) -> clusterStep cluster callback vm (ownSequence lastSyncedRef)
    _ -> ownSequence lastSyncedRef

  setUpAddrs = Set.fromList $ AbiAddress . forceAddr <$> Map.keys vm.env.contracts

  syncSharedWholeCalls lastSyncedRef = do
    novelty <- asks (.cfg.campaignConf.feedback.interactionNovelty)
    fills <- gets fillsDictionary
    when (novelty && fills) $ do
      shared <- asks (.sharedWholeCalls) >>= liftIO . readIORef
      let sz = Set.size shared
      prev <- liftIO $ readIORef lastSyncedRef
      when (sz > prev) $ do
        liftIO $ writeIORef lastSyncedRef sz
        modify' $ \worker -> (worker { genDict = gaddCalls shared worker.genDict } :: WorkerState)

  ownSequence lastSyncedRef = do
    syncSharedWholeCalls lastSyncedRef
    deep <- gets (isDeep . (.core))
    (start, between, next) <- if deep then chooseStart else (Nothing, [],) . Make <$> ownMaterial
    known <- asks (.cfg.campaignConf.knownAddresses)
    knowingContractsOf (if known then start else Nothing) $ do
      let play choices = callseqWith (Just $ beginningAt start) Generated callback vm $ map (pure . Just) between <> choices
      case next of
        Make material -> randseq material vm.env.contracts >>= void . play . map (fmap Just)
        LeaveAgain revival -> do
          -- asked for a call after the last one: no failure ended the sequence before
          arrivedRef <- liftIO $ newIORef False
          (end, _) <- play [Nothing <$ liftIO (writeIORef arrivedRef True)]
          arrived <- liftIO $ readIORef arrivedRef
          when arrived $ leaveAgain revival end
    modify' $ \worker ->
      let !live = forceActiveAddrs $ filter (`Set.member` setUpAddrs) worker.genDict.activeAddrs
      in (worker { genDict = worker.genDict { activeAddrs = live } } :: WorkerState)

  -- A state of the pool can have contracts that came after setUp. Nobody told this worker their
  -- addresses, or it has forgotten them. It knows them while its sequence goes on from there.
  knowingContractsOf Nothing sequenceOf = sequenceOf
  knowingContractsOf (Just saved) sequenceOf = do
    before <- gets (Map.lookup AbiAddressType . (.genDict.constants))
    beforeActive <- gets (.genDict.activeAddrs)
    let created = Set.fromList $ AbiAddress . forceAddr <$> Map.keys (saved.state.env.contracts `Map.difference` vm.env.contracts)
        change f = modify' $ \worker -> (worker { genDict = f worker.genDict } :: WorkerState)
    change $ (if null created then id else noteActiveAddrs (Set.toList created)) . withAddresses created
    sequenceOf
    change $ \dict ->
      let kept = filter (`Set.member` setUpAddrs) dict.activeAddrs
          !merged = forceActiveAddrs $ take maxActiveAddrs $ kept <> filter (`notElem` kept) beforeActive
      in dict { constants = MapStrict.alter (const before) AbiAddressType dict.constants, activeAddrs = merged }

  checkMessages = do
     -- Non-blocking drain of all pending messages so workerChan never retains old broadcasts
     msg <- liftIO $ atomically $ tryReadTChan bus
     case msg of
       Nothing -> pure ()
       Just m -> handleMessage m >> checkMessages

  handleMessage msg = case Just msg of
       Just (WrappedMessage _ (ToFuzzer tid (SolutionFound _))) -> do
          workerId <- gets (.workerId)
          when (tid == workerId) $ do
             -- Received help!
             pure ()
       Just (WrappedMessage _ (ToFuzzer tid DumpLcov)) -> do
          workerId <- gets (.workerId)
          when (tid == workerId) $ do
            env <- ask
            liftIO $ do
               let contracts = Map.elems env.dapp.solcByName
               dir <- maybe getCurrentDirectory pure env.cfg.campaignConf.corpusDir
               void $ saveLcovHook env dir env.sourceCache contracts
               putStrLn $ "Fuzzer " ++ show workerId ++ ": dumped LCOV coverage."
            pure ()
       Just (WrappedMessage _ (ToFuzzer tid (FuzzSequence txs prob))) -> do
          workerId <- gets (.workerId)
          when (tid == workerId) $ do
             modify' $ \s -> s { prioritizedSequences = (prob, txs) : s.prioritizedSequences }
             pure ()
       Just (WrappedMessage _ (ToFuzzer tid ClearPrioritization)) -> do
          workerId <- gets (.workerId)
          when (tid == workerId) $ do
             modify' $ \s -> s { prioritizedSequences = [] }
             pure ()
       Just (WrappedMessage _ (ToFuzzer tid (ExecuteSequence txs trace replyVar))) -> do
          workerId <- gets (.workerId)
          -- Only worker 0 responds; tid is expected to be 0 from MCP.
          when (tid == workerId && workerId == 0) $ do
             report <- executeSeq trace vm txs
             liftIO $ atomically $ putTMVar replyVar report
       Just (WrappedMessage _ (ToFuzzer tid (EnableSampling sig))) -> do
          workerId <- gets (.workerId)
          when (tid == workerId) $
             modify' $ \s ->
               if Map.size s.sampledFunctions >= maxSampledFunctions
                  || Map.member sig s.sampledFunctions
               then s
               else s { sampledFunctions =
                          Map.insert sig emptySampleStats s.sampledFunctions }
       Just (WrappedMessage _ (ToFuzzer tid ClearSampling)) -> do
          workerId <- gets (.workerId)
          when (tid == workerId) $
             modify' $ \s -> s { sampledFunctions = Map.empty }
       _ -> pure ()

-- | Is it for this worker to shrink the test further? We shrink only tests
-- which were solved on this worker. Some another thread shrinks, see 'isShortenedLater'.
toShrink :: Env -> Int -> Int -> EchidnaTest -> Bool
toShrink env worker shrinkLimit test = case test.state of
  Large n | test.workerId == Just worker && not (isShortenedLater env test) -> n < shrinkLimit
  _ -> False

-- | One round of shrinking for the tests of this worker
shrinkTests
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete -> m ()
shrinkTests vm = do
  wid <- gets (.workerId)
  env <- ask
  updateTests $ \test -> do
    if test.workerId == Just wid && not (isShortenedLater env test) then do
      asks (.cluster) >>= mapM_ (`countShrink` test)
      shrinkTest vm test
    else
      pure Nothing

-- | Replay a concrete sequence and return a compact JSON report.
--   Uses 'execTx' directly so the running fuzzing campaign is not perturbed
--   (no coverage/corpus side effects).
--   When @includeTrace@ is 'True' the report additionally carries a @trace@
--   field with the EVM trace tree of the LAST tx (intermediate trees are
--   skipped to keep cost bounded — 'showTraceTree' is expensive).
executeSeq
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => Bool -> VM Concrete -> [Tx] -> m String
executeSeq includeTrace vm0 txs = do
  dapp <- asks (.dapp)
  let step (acc, mbFailed, mbFailedStatus, vm) (i, tx) = do
        let burnedBefore = vm.burned
        (vmResult, vm') <- execTx vm tx
        let txResult = getResult vmResult
        txStr <- ppTx vm' False tx
        let events = extractEvents True dapp vm'
            status = txStatus txResult events
            failed       = if status == "completed" then mbFailed       else mbFailed       <|> Just i
            failedStatus = if status == "completed" then mbFailedStatus else mbFailedStatus <|> Just status
            gasUsed = vm'.burned - burnedBefore
            entry = object
              [ "index"    .= i
              , "call"     .= txStr
              , "status"   .= status
              , "result"   .= show txResult
              , "gas_used" .= gasUsed
              , "logs"     .= map T.unpack events
              ]
        pure (entry : acc, failed, failedStatus, vm')
  (entries, mbFailed, mbFailedStatus, finalVm) <-
      foldM step ([], Nothing, Nothing, vm0) (zip [1 :: Int ..] txs)
  let overall = case mbFailedStatus of
        Just "assertion_failed" -> "assertion_failed" :: String
        Just _                  -> "reverted"
        Nothing                 -> "completed"
      baseFields =
        [ "status"             .= overall
        , "transaction_count"  .= length txs
        , "failed_tx_index"    .= mbFailed
        , "final_block_number" .= show (EVM.forceLit finalVm.block.number)
        , "final_timestamp"    .= show (EVM.forceLit finalVm.block.timestamp)
        , "transactions"       .= reverse entries
        ]
      traceField
        | includeTrace && not (null txs) =
            [ "trace" .= T.unpack (showTraceTree dapp finalVm) ]
        | otherwise = []
  pure $ BL8.unpack $ encode $ object (baseFields ++ traceField)

txStatus :: TxResult -> [Text] -> String
txStatus result events
  | any isAssertionLog events                     = "assertion_failed"
  | result `elem` [ReturnTrue, ReturnFalse, Stop] = "completed"
  | otherwise                                     = "reverted"

isAssertionLog :: Text -> Bool
isAssertionLog event =
  "AssertFail" `T.isInfixOf` event || "Panic(AbiUInt 256 1)" `T.isInfixOf` event

-- | What a sequence is made of
data Material = Material
  { corpus     :: Corpus
  , freshShare :: Double
    -- ^ The share of sequences that take nothing from the corpus
  , room       :: Int
    -- ^ The number of calls
  }

-- | What comes after the calls that lead from the start to where the sequence wants to begin
data Next
  = Make Material
  | LeaveAgain Revival
    -- ^ Nothing: these calls make a state again that had left the pool, which gets it back

-- | Put a state back into the pool where the last sequence ended.
leaveAgain :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => Revival -> VM Concrete -> m ()
leaveAgain revival end = do
  env <- ask
  kind <- gets (.core)
  values <- gets (.storedValues)
  let whole = foldMap (reverse . (.calls)) revival.reviveFrom <> revival.reviveBy
  liftIO $ leaveStartWith (reviveState revival.revived) env kind revival.wayBefore whole values end

-- | The rules of the campaign for the kind of this worker
ownStrategy :: (MonadReader Env m, MonadState WorkerState m) => m Strategy
ownStrategy = do
  env <- ask
  strategyFor env.cfg.campaignConf (isJust env.starts) <$> gets (.core)

-- | One entry of a corpus, which must not be empty
selectBy :: MonadRandom m => CorpusSelectionMode -> Corpus -> m (Int, [Tx])
selectBy = \case
  SelectHybrid   -> selectEntryHybrid
  SelectWeighted -> selectEntry
  SelectByRank   -> selectEntryByRank
  SelectUniform  -> selectEntryUniform

-- | What the rules give a worker for each sequence. Only 'chooseStart' takes something else.
ownMaterial :: (MonadReader Env m, MonadState WorkerState m, MonadIO m) => m Material
ownMaterial = Material <$> ownCorpus <*> gets (.rules.freshShare) <*> asks (.cfg.campaignConf.seqLen)

-- | Where the next sequence of a worker of a deep kind begins, if not after setUp, the calls
-- that it makes there first, and what the others are made of.
--
-- What a sequence of the corpus found, its calls find again only where it began. So one is
-- chosen first, by its weight, and the new sequence begins at that state. The mutators get
-- it and all others that began there, so each is taken as often as from the whole corpus.
-- When that state is gone, the calls from the nearest one before it that is still there come
-- first. If they took more than half of the sequence, too little would be left to find
-- something new, so nothing is taken from the corpus then. With 'RefreshRevive' the sequence
-- makes only these calls, as far as it has room, and puts the state back where they lead.
--
-- Without the corpus it begins at any state of the pool or, all with the same chance, at
-- one on the way there, and setUp is one of them.
chooseStart
  :: (MonadRandom m, MonadReader Env m, MonadState WorkerState m, MonadIO m)
  => m (Maybe SavedState, [Tx], Next)
chooseStart = do
  kind <- gets (.core)
  strategy <- ownStrategy
  own <- ownMaterial
  poolRef <- asks (.starts)
  pool <- maybe (pure emptyPool) (liftIO . readIORef) poolRef
  let
    wayTo entry = Map.findWithDefault [] (kind, entry) pool.beginnings
    count how = modify' $ \worker ->
      (worker { beginnings = MapStrict.insertWith (+) how 1 worker.beginnings } :: WorkerState)
    begin start between next how = do
      count how
      liftIO $ forM_ poolRef $ \ref -> forM_ start $ \saved -> atomicModifyIORef' ref $ \now -> (useState saved now, ())
      pure (start, between, next)
    withoutCorpus = do
      let material = Material { corpus = mempty, freshShare = 0, room = own.room }
      start <- if null pool.states then pure Nothing else do
        saved <- snd . (`Map.elemAt` pool.states) <$> getRandomR (0, length pool.states - 1)
        let alive = mapMaybe ((`Map.lookup` pool.states) . (.number)) saved.way
        rElem $ Nothing :| map Just alive
      begin start [] (Make material) $ if isJust start then OnTheWay else AfterSetUp
  share <- asks (.cfg.campaignConf.fromSetUp)
  -- without the setting no dice are thrown
  atSetUp <- if share > 0 then (< share) <$> getRandom else pure False
  let aliveBreak = mapMaybe (`Map.lookup` pool.states) pool.frontier
      aliveDiverse = mapMaybe (`Map.lookup` pool.states) pool.diverseFrontier
      hasFrontier = not (null aliveBreak) || not (null aliveDiverse)
  useFrontier <- if strategy.useFrontier && hasFrontier then (< (0.20 :: Float)) <$> getRandom else pure False
  onlyFresh <- (<= own.freshShare) <$> getRandom
  if atSetUp then begin Nothing [] (Make own { corpus = Set.filter (null . wayTo) own.corpus }) AfterSetUp
  else if useFrontier then do
    useDiverse <- if null aliveBreak then pure True
                  else if null aliveDiverse then pure False
                  else getRandom :: MonadRandom m => m Bool
    let lane = if useDiverse then aliveDiverse else aliveBreak
    pickNewest <- getRandom :: MonadRandom m => m Bool
    saved <- case lane of
      (first:_) | pickNewest -> pure first
      _                      -> rElem (NE.fromList lane)
    let fromSaved entry = map (.number) (take 1 $ wayTo entry) == map (.number) (take 1 saved.way)
        material = Material { corpus = Set.filter fromSaved own.corpus, freshShare = 0.25, room = own.room }
    begin (Just saved) [] (Make material) OwnState
  else if onlyFresh || null own.corpus then withoutCorpus else do
    way <- wayTo <$> selectBy strategy.selectMode own.corpus
    let (start, between) = nearest pool way
        fromThere entry = map (.number) (take 1 $ wayTo entry) == map (.number) (take 1 way)
        material = Material { corpus = Set.filter fromThere own.corpus, freshShare = 0, room = own.room - length between }
        revival = if strategy.refreshMode == RefreshRevive then reviveWithin own.room pool way else Nothing
        how | not (null between) = BeforeIt
            | isJust start = OwnState
            | otherwise = AfterSetUp
    if | 2 * length between <= own.room -> begin start between (Make material) how
       | Just again <- revival -> begin again.reviveFrom again.reviveBy (LeaveAgain again) Revived
       | otherwise -> count PassedOver >> withoutCorpus

-- | Generate a new sequences of transactions, either using the corpus or with
-- randomly created transactions. Each action gives one transaction, see 'callseqDeciding'.
randseq
  :: (MonadRandom m, MonadReader Env m, MonadState WorkerState m, MonadIO m)
  => Material
  -> Map (Expr 'EAddr) Contract
  -> m [m Tx]
randseq material deployedContracts = do
  -- 1. Check for prioritized sequences injected via tools
  prioritized <- gets (.prioritizedSequences)

  mbSeq <- if null prioritized
           then pure Nothing
           else do
             -- Select a prioritized sequence based on probability
             (prob, seqPrototype) <- rElem (NE.fromList prioritized)
             useIt <- (<= prob) <$> getRandom
             pure $ if useIt then Just seqPrototype else Nothing

  case mbSeq of
    Just seqPrototype -> map pure <$> genPrioritizedSeq material deployedContracts seqPrototype
    Nothing -> gets (.rules.build) >>= \case
      EchidnaMutators -> genStandardSeq material deployedContracts
      MedusaStrategies -> genMedusishSeq material deployedContracts

-- | Replay the corpus as the first runs of the cores. Each core gets all files,
-- then every one of them runs in one of the workers, and all learn from it. What
-- they could not have made themselves runs without them.
replayAsRuns
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => m () -> VM Concrete -> FoundryCore -> [(FilePath, IO (Maybe [Tx]))] -> m ()
replayAsRuns callback vm core corpus = do
  given <- forM corpus $ \file@(_, readTxs) -> liftIO $ (file,) <$> (readTxs >>= importSequence core)
  let refused = [ (file, why) | (file, Left why) <- given ]
  unless (null corpus) $ pushWorkerEvent $ Worker.Log $ "The Foundry core took " <> show (length corpus - length refused)
    <> " of " <> show (length corpus) <> " start files, refused " <> show (length refused)
    <> concat [ ", the first, " <> name <> ", because " <> T.unpack why | ((name, _), why) <- take 1 refused ]
  noteNumbers core
  callback
  runFiles
  replayCorpusWith vm (\txs -> callseqWithStateFlush callback vm txs True >> shrinkOwn) (shareOf core $ fst <$> refused)
  where
  -- A worker already makes runs of its own here, when others still run the last files
  -- and between two files of a large corpus.
  runFiles = do
    left <- gets $ maybe 0 (.filesLeft) . (.coreNumbers)
    when (left > 0) $ do
      ran <- foundryRun callback vm StartupCorpus core (fst <$> corpus)
      -- It can last for hours, too long to leave a failure as it was found.
      shrinkOwn
      when ran runFiles
  shrinkOwn = do
    limit <- asks (.cfg.campaignConf.shrinkLimit)
    worker <- gets (.workerId)
    env <- ask
    tests <- liftIO $ traverse readIORef env.testRefs
    when (any (toShrink env worker limit) tests) $ shrinkTests vm >> callback >> shrinkOwn

-- | The corpus of this worker's kind
ownCorpus :: (MonadReader Env m, MonadState WorkerState m, MonadIO m) => m Corpus
ownCorpus = do
  env <- ask
  core <- gets (.core)
  liftIO $ readIORef (corpusFor env core)

-- | Generate a sequence of transactions based on a prioritized prototype
genPrioritizedSeq
  :: (MonadRandom m, MonadReader Env m, MonadState WorkerState m, MonadIO m)
  => Material
  -> Map (Expr 'EAddr) Contract
  -> [(Text, [Maybe AbiValue])]
  -> m [Tx]
genPrioritizedSeq material deployedContracts seqPrototype = do
       env <- ask
       let world = env.world
           seqLen = material.room

       -- 2. If a prioritized sequence is selected:
       -- Expand the prototype into concrete transactions
       let expandPrototype [] = return []
           expandPrototype [p] = do
               tx <- genTxFromPrototype world deployedContracts p
               return [tx]
           expandPrototype (p:ps) = do
               tx <- genTxFromPrototype world deployedContracts p
               -- Insert random transactions between prototype transactions to increase fuzzing diversity
               n <- getRandomR (0, 3)
               rndTxs <- replicateM n (genTx world deployedContracts)
               rest <- expandPrototype ps
               return ((tx : rndTxs) ++ rest)

       expandedTxs <- expandPrototype seqPrototype
       let corpusSet = material.corpus
       wid <- gets (.workerId)

       -- Select a prefix from the existing corpus
       -- Special handling for worker 0: always use empty prefix (position 0)
       prefix <- if Set.null corpusSet || wid == 0
                 then pure []
                 else do
                   -- Pick a random sequence from corpus
                   idx <- getRandomR (0, Set.size corpusSet - 1)
                   let (_, cTxs) = Set.elemAt idx corpusSet
                   let middleLen = length expandedTxs
                   let maxPrefix = seqLen - middleLen
                   if maxPrefix <= 0
                     then pure []
                     else do
                       -- Take a random prefix length
                       k <- getRandomR (0, min (length cTxs) maxPrefix)
                       pure (take k cTxs)

       let combined = prefix ++ expandedTxs
       let len = length combined

       -- Pad with random transactions if sequence is too short
       if len < seqLen
         then do
           paddingTxs <- replicateM (seqLen - len) (genTx world deployedContracts)
           pure (combined ++ paddingTxs)
         else
           pure (take seqLen combined)

-- | Generate a sequence of transactions using standard fuzzing techniques
genStandardSeq
  :: (MonadRandom m, MonadReader Env m, MonadState WorkerState m, MonadIO m)
  => Material
  -> Map (Expr 'EAddr) Contract
  -> m [m Tx]
genStandardSeq material deployedContracts = do
       env <- ask
       rules <- gets (.rules)
       strategy <- ownStrategy
       let world = env.world
           mutConsts = case fromIntegral <$> strategy.mutationConsts of
             [c1, c2, c3, c4] -> (c1, c2, c3, c4)
             -- never so: 'strategyFor' gives four
             _ -> fromConsts env.cfg.campaignConf.mutConsts
           seqLen = material.room

       -- 3. Standard fuzzing behavior (no prioritized sequence selected)
       -- Generate new random transactions
       -- A foundry worker comes here for a sequence that its core cannot give, and
       -- its rule is for the calls of the core.
       core <- gets (.core)
       let decide = if isMedusish core then rules.decide else SequenceFirst
       -- the values of the storage come in when the call runs, and only into new calls
       randTxs <- map (>>= withStoredValue) <$> decideBy decide (replicate seqLen $ genTx world deployedContracts)
       -- Generate a random mutator
       cmut <- if | seqLen == 1 -> seqMutatorsStateless mutConsts
                  | env.cfg.campaignConf.feedback.repeatMutation -> seqMutatorsStatefulActive mutConsts
                  | otherwise -> seqMutatorsStateful mutConsts
       -- Fetch the mutator
       let mut = getCorpusMutationWith (fmap snd . selectBy strategy.mutatorSelect) env.cfg.campaignConf.smallSteps cmut
           effFresh = maybe id min strategy.freshShareCap material.freshShare
       onlyFresh <- if effFresh > 0 then (<= effFresh) <$> getRandom else pure False
       if null material.corpus || onlyFresh
         then pure randTxs -- Use the generated random transactions
         else mut pure seqLen material.corpus randTxs -- Apply the mutator

-- | Generate a sequence of transactions as Medusa does
genMedusishSeq
  :: (MonadRandom m, MonadReader Env m, MonadState WorkerState m, MonadIO m)
  => Material
  -> Map (Expr 'EAddr) Contract
  -> m [m Tx]
genMedusishSeq material deployedContracts = do
  env <- ask
  rules <- gets (.rules)
  strategy <- ownStrategy
  (slots, changed) <- (if strategy.medusaRepeat then medusishBaseActive else medusishBaseWith)
    (fmap snd . selectBy strategy.selectMode) material.freshShare material.room material.corpus
  decideBy rules.decide $ zipWith ($) (fmap (inNewBlock env.cfg.txConf) : repeat id) $ slots <&> \case
    Fresh -> genTx env.world deployedContracts >>= withStoredValue
    Kept tx -> if changed then gets (.genDict) >>= \dict -> changeTx dict tx else pure tx

-- | Choose all calls now, or leave each until its turn.
decideBy :: Monad m => Decide -> [m Tx] -> m [m Tx]
decideBy SequenceFirst choices = map pure <$> sequence choices
decideBy CallByCall choices = pure choices
