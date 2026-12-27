{-# LANGUAGE GADTs #-}
{-# LANGUAGE DataKinds #-}

module Echidna.Execution where

import Control.Concurrent.STM (atomically, modifyTVar', writeTChan)
import Control.DeepSeq (force)
import Control.Monad (when, unless, forM, forM_, foldM, join, void, zipWithM)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Random.Strict (MonadRandom)
import Control.Monad.Reader (MonadReader, asks, liftIO, ask, local, runReaderT)
import Control.Monad.State.Strict
  (MonadState(..), StateT(..), gets, MonadIO, modify')
import Data.Binary.Get (runGetOrFail)
import Data.ByteString.Lazy qualified as LBS
import Data.IORef (newIORef, readIORef, atomicModifyIORef', modifyIORef', writeIORef)
import Data.List qualified as List
import Data.Map (Map, (\\))
import Data.Map qualified as Map
import Data.Map.Strict qualified as MapStrict
import Data.Maybe (catMaybes, isJust, mapMaybe)
import Data.Primitive.PrimVar (atomicReadInt)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector qualified as V

import Data.Text (Text)
import UnliftIO.Exception (tryAny)

import EVM (cheatCode)
import EVM.ABI (getAbi, AbiType(AbiAddressType, AbiTupleType), AbiValue(..), abiValueType)
import EVM.Types (VM(..), VMResult(..), VMType(..), Expr(..))
import EVM.Types qualified as EVM

import Echidna.ABI
import Echidna.Cluster.Breaks (collectBreak, collectFalsified, collectMissed, describeFailure, failedCall)
import Echidna.Cluster.Hooks (finishSequence)
import Echidna.Events (extractEventValues)
import Echidna.Evm2 (noteCause, noteChecked)
import Echidna.Exec
import Echidna.LogicalCoverage (updateLogicalCoverage)
import Echidna.Minimize.Replay (compactVM)
import Echidna.Types.Campaign
import Echidna.Types.Cluster (BreakCollector(..), SequenceOrigin(..))
import Echidna.Types.Config
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Core (CoreKind(..), Decide(..), Keep(..), Rules(..), ValuesLive(..))
import Echidna.Types.Coverage (coverageStats)
import Echidna.Types.InterWorker (WrappedMessage(..), Message(..), BroadcastMsg(NewCoverageInfo), AgentId(..))
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Types.Signature (FunctionName, SolSignature)
import Echidna.Types.Test
import Echidna.Test (checkETest, checkETestWith, compactVMForReport, getResultFromVM)
import Echidna.Types.Test qualified as Test
import Echidna.Types.Tx (TxCall(..), Tx(..), TxConf(..), basicTx, getResult)
import Echidna.Types.Worker (WorkerEvent(..))
import Echidna.Types.World (MedusaFunctions(..), World(..))
import Echidna.Unconfirmed (Dispute(..), Run(..), askHevm, keep, keepFirst, runInHevm, whereTheyPart)
import Echidna.Worker (pushWorkerEvent)

-- | Run all the transaction sequences from the corpus and accumulate campaign
-- state. Can be used to minimize corpus as the final campaign state will
-- contain minimized corpus without sequences that didn't increase the coverage.
replayCorpus
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => m () -- ^ Publish the current worker state
  -> VM Concrete -- ^ VM to start replaying from
  -> [(FilePath, IO (Maybe [Tx]))] -- ^ corpus to replay
  -> m ()
replayCorpus publishState vm txSeqs =
  forM_ (zip [1..] txSeqs) $ \(i, (file, readTxs)) -> liftIO readTxs >>= \case
    Nothing -> pushWorkerEvent (Log ("Not a readable transaction sequence, skipped: " <> file))
    Just txSeq -> do
      let maybeFaultyTx =
            List.find (\tx -> LitAddr tx.dst `notElem` Map.keys vm.env.contracts) $
              List.filter (\case Tx { call = NoCall } -> False; _ -> True) txSeq
      case maybeFaultyTx of
        Nothing -> do
          _ <- callseqWithStateFlush publishState vm txSeq True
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

-- | 'callseqWithStateFlush' for a sequence of the given origin. The origin only
-- matters in a cluster, where it decides who gets credit for new coverage.
callseqFrom
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => SequenceOrigin
  -> m ()
  -> VM Concrete
  -> [Tx]
  -> m (VM Concrete, Bool)
callseqFrom origin publishState vm txSeq = callseqDeciding origin publishState vm (pure <$> txSeq)

-- | 'callseqFrom' for calls that are chosen one by one: each action gives a
-- call, right before that call runs.
callseqDeciding
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => SequenceOrigin
  -> m ()
  -> VM Concrete
  -> [m Tx]
  -> m (VM Concrete, Bool)
callseqDeciding origin publishState vm choices = do
  env <- ask
  -- First, we figure out whether we need to execute with or without coverage
  -- optimization and gas info, and pick our execution function appropriately
  let
    conf = env.cfg.campaignConf
    coverageEnabled = conf.coverageEnabled
  -- the logs of the last call from before its revert was undone, which have the
  -- reason of a failed assertion
  logsRef <- liftIO $ newIORef []
  let
    optC = case env.breakCollector of
      Nothing -> execTxOptC
      Just _ -> execTxOptCObserving $ \vmi -> let !callLogs = vmi.logs in writeIORef logsRef callLogs
    execFunc = case origin of
      -- keep the state before the last call, to check what that call reaches
      FromHub beforeLast -> \vmi tx -> liftIO (writeIORef beforeLast (Just vmi)) >> optC vmi tx
      _ | coverageEnabled -> optC
        | otherwise -> execTx
    isReplaying = case origin of StartupCorpus -> True; _ -> False

  -- Run each call sequentially. This gives us the result of each call
  -- and the new state
  let vm0 = resetTxTransientState vm
  -- in a cluster it matters which calls found something, and each failed
  -- assertion counts
  foundRef <- liftIO $ newIORef (0 :: Int, [])
  -- the calls so far, the last one first
  ranRef <- liftIO $ newIORef []
  -- with 'UpToFinding' the calls up to the last one that found something
  keptRef <- liftIO $ newIORef []
  rules <- gets (.rules)
  dictBefore <- gets (.genDict)
  -- the background thread starts from the states before the calls that found something
  let keepsStates = isJust env.cluster
  let
    watched vmi tx = do
      (r, new) <- foundNew $ execFunc vmi tx
      (ix, _) <- liftIO $ readIORef foundRef
      let !before = if new && keepsStates then Just $! compactVM vmi else Nothing
      liftIO $ modifyIORef' foundRef $ \(_, found) -> (ix + 1, if new then (ix, before) : found else found)
      callLogs <- liftIO $ readIORef logsRef
      ran <- liftIO $ readIORef ranRef
      forM_ env.breakCollector $ \collector -> collectBreak collector vm0 callLogs (reverse ran) tx (snd r)
      pure r
  -- With evm2, every so many sequences one is run in hevm as well, and some of
  -- the first worker's early ones, so that a wrong engine shows soon.
  nth <- (+ 1) <$> gets (.ncallseqs)
  workerId <- gets (.workerId)
  let checked = case env.evm2 of
        Just evm2 | conf.engine == FastEvm && conf.engineCheck > 0 && (nth `mod` conf.engineCheck == 0 || early) -> Just evm2
        _ -> Nothing
      early = workerId == 0 && nth `elem` [2, 10, 100]
  endsRef <- liftIO $ newIORef []
  let
    run vmi tx = do
      liftIO $ modifyIORef' ranRef (tx :)
      (r, new) <- foundNew $ maybe execFunc (const watched) env.breakCollector vmi tx
      when (rules.decide == CallByCall) $ learn $ valuesOfCall env rules dictBefore vmi tx r
      when (rules.keep == UpToFinding && new) $ do
        calls <- liftIO $ reverse <$> readIORef ranRef
        keepSequence calls
        liftIO $ writeIORef keptRef calls
      pure r
    -- keeps how each call ended, for the comparison
    kept vmi tx = do
      r <- run vmi tx
      liftIO $ modifyIORef' endsRef (r :)
      pure r
  disputed <- liftIO $ newIORef mempty
  let ownDisputes e = e { evm2 = (\evm2 -> evm2 { disputed }) <$> e.evm2 } :: Env
  -- a sequence of the corpus runs whole: what it reached before, it has to reach again
  let endAtFailure = rules.endAtFailure && not isReplaying
  (results, vm', eventDiffs) <- local ownDisputes $ evalSeq publishState endAtFailure vm0 (if isJust checked then kept else run) choices
  let ran = fst <$> results
  disputes <- liftIO $ readIORef disputed
  forM_ env.evm2 $ \evm2 -> if
    | isJust checked -> do
        ends <- liftIO $ reverse <$> readIORef endsRef
        checkInHevm evm2 vm0 ran $ Just $ Run ends Nothing
    | not (null disputes) -> checkInHevm evm2 vm0 ran Nothing
    | otherwise -> pure ()
  forM_ env.breakCollector $ \collector -> liftIO $ atomically $ modifyTVar' collector.executed (+ length ran)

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
    updated <- foldM
      (\acc (tx, result) -> updateLogicalCoverage conf.logicalCoverageMaxReasons vm' tx result acc)
      current
      results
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
      finishSequence cluster origin [ (ix, before) | (ix, Just before) <- found ] ran
  when intoCorpus $ do
    saved <- case rules.keep of
      AllCalls -> ran <$ keepSequence ran
      UpToFinding -> liftIO $ readIORef keptRef
    newSize <- liftIO $ totalCorpusSize env
    (points, numCodehashes) <- liftIO $ coverageStats env.coveragePoints env.coverageRefInit env.coverageRefRuntime
    edges <- liftIO $ atomicReadInt env.coverageEdgePoints
    pushWorkerEvent NewCoverage { points
                                , numCodehashes
                                , edges
                                , corpusSize = newSize
                                , transactions = saved
                                }

    -- Broadcast new coverage to other agents (e.g. Symbolic)
    workerId <- gets (.workerId)
    liftIO $ atomically $ writeTChan env.bus (WrappedMessage (FuzzerId workerId) (Broadcast (NewCoverageInfo points saved isReplaying)))

  -- Unless it was done after each call, we now try to parse the return values as
  -- solidity constants, and add them to 'GenDict', together with the new addresses
  when (rules.decide == SequenceFirst) $
    learn $ Map.unionsWith Set.union
      [returnValues results dictBefore.rTypes, eventDiffs, newAddresses vm vm']
  when (rules.valuesLive == OneSequence) $
    modify' $ \workerState -> workerState { genDict = dictBefore }

  modify' $ \workerState ->
    -- Update the worker state
    workerState
      { -- Reset the new coverage flag
        newCoverage = False
        -- Keep track of the number of calls to `callseq`
      , ncallseqs = workerState.ncallseqs + 1
      }

  pure (resetTxTransientState vm', newCoverage)

-- | Append values to the dictionary of the worker
learn :: MonadState WorkerState m => Map AbiType (Set AbiValue) -> m ()
learn values = do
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

-- | Add calls to the corpus of this worker's kind. Their weight there is the
-- number of the sequence that this worker runs.
keepSequence :: (MonadIO m, MonadReader Env m, MonadState WorkerState m) => [Tx] -> m ()
keepSequence [] = pure ()
keepSequence txs = do
  env <- ask
  core <- gets (.core)
  ncallseqs <- gets (.ncallseqs)
  -- An entry that is not evaluated keeps much more in memory than its calls.
  -- Only the new one can be, so the time does not grow with the corpus.
  let !entry = force (ncallseqs + 1, txs)
  liftIO $ atomicModifyIORef' (corpusFor env core) $ \corp -> (Set.insert entry corp, ())

-- | Run a sequence of evm2 in hevm as well. Where the engines differ hevm is
-- right, so a test that fails there has failed, even if evm2 does not see it.
-- The run in evm2, if it is given, is compared call by call.
checkInHevm
  :: (MonadIO m, MonadThrow m, MonadReader Env m, MonadState WorkerState m)
  => Evm2 -> VM Concrete -> [Tx] -> Maybe Run -> m ()
checkInHevm evm2 vm0 txs fast = do
  env <- ask
  hevm <- liftIO $ runInHevm env vm0 txs
  let difference = fast >>= \run -> whereTheyPart txs run hevm
  when (isJust fast) $ liftIO $ noteChecked evm2 difference
  -- the state before the first call, and that after each one
  missed <- concat <$> zipWithM failuresInHevm (List.inits txs) (vm0 : map snd hevm.ends)
  -- a test that got better values is named once, with the call of the best
  let cause | null missed = "a sequence of evm2 ends differently in hevm"
            | otherwise = "hevm fails, evm2 does not: " <> List.intercalate ", "
                [ name <> " after call " <> show n | (name, n) <- Map.toList $ Map.fromList missed ]
  unless (null missed) $ liftIO $ noteCause evm2 cause
  when (isJust difference || not (null missed)) $ liftIO $
    keep env evm2 Dispute { cause, says = [], vm0, txs, hevm, fast }

-- | The tests that are still open and fail in this state of hevm, with the
-- number of calls before it. They count as failed from here on, and so do new breaks.
failuresInHevm
  :: (MonadIO m, MonadThrow m, MonadReader Env m, MonadState WorkerState m)
  => [Tx] -> VM Concrete -> m [(String, Int)]
failuresInHevm txs vm = do
  env <- ask
  let lastCall = if null txs then Nothing else Just (last txs).call
  tests <- forM env.testRefs $ \ref -> liftIO (readIORef ref) >>= \test ->
    if not (isOpen test) || otherFunction lastCall test then pure Nothing else do
      answer <- liftIO $ tryAny $ runReaderT (checkETest test vm) env
      -- another worker can have found a failure while hevm ran
      now <- liftIO $ readIORef ref
      case answer of
        Right (value, vm') | isOpen now -> recordAnswer txs now vm value vm' >>= \case
          Nothing -> pure Nothing
          Just test' -> Just (show test.testType) <$ liftIO (writeIORef ref test')
        _ -> pure Nothing
  breaks <- forM (if null txs then Nothing else env.breakCollector) $ \collector -> collectMissed collector txs vm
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

-- | 'execTxOptC' that shows the VM like 'execTxWithCovObserving'.
execTxOptCObserving
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m, MonadThrow m)
  => (VM Concrete -> IO ())
  -> VM Concrete -> Tx
  -> m (VMResult Concrete, VM Concrete)
execTxOptCObserving observe vm tx = do
  env <- ask
  slot <- gets (.covSlot)
  ((res, grew), vm') <- runStateT (execTxWithCovObserving observe (env.coverageSlots V.! slot) tx) (resetTxTransientState vm)
  let vm'' = clearTxBookkeeping vm'
  when grew $ do
    modify' $ \workerState ->
      let
        dict' = case tx.call of
          SolCall c -> gaddCalls (Set.singleton c) workerState.genDict
          _ -> workerState.genDict
      in workerState { newCoverage = True, genDict = dict' }
  pure (res, vm'')

-- | Given an initial 'VM' state and a way to run transactions, evaluate a list
-- of transactions, constantly checking if we've solved any tests. Each action
-- of the list gives a transaction and is run right before that transaction.
evalSeq
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => m () -- ^ Publish the current worker state
  -> Bool -- ^ Whether the sequence ends where a test fails that was open
  -> VM Concrete -- ^ Initial VM
  -> (VM Concrete -> Tx -> m (result, VM Concrete))
  -> [m Tx]
  -> m ([(Tx, result)], VM Concrete, Map AbiType (Set AbiValue))
evalSeq publishState endAtFailure vm0 execFunc = go 0 vm0 [] Map.empty where
  go made vm executedSoFar eventDiffs choices = do
    -- NOTE: we do reverse here because we build up this list by prepending,
    -- see the last line of this function.
    let lastCall = case executedSoFar of { tx : _ -> Just tx.call; [] -> Nothing }
    failedInCall <- updateAndSeeFailures $ \test ->
      if otherFunction lastCall test then pure Nothing else updateOpenTest vm0 vm (reverse executedSoFar) test
    interval <- gets (.rules.invariants)
    let due = maybe False (\n -> n > 0 && made `mod` n == 0) interval
    -- before the next call is chosen: a core that chose one waits for its end
    failedWhenAsked <- if due then askInvariants vm0 vm executedSoFar else pure False
    modify' $ \workerState -> workerState { ncalls = workerState.ncalls + 1 }
    publishState
    let ends = endAtFailure && (failedInCall || failedWhenAsked)
    case if ends then [] else choices of
      [] -> do
        when (isJust interval && not due) $ void $ askInvariants vm0 vm executedSoFar
        pure ([], resetTxTransientState vm, eventDiffs)
      (choose : remainingChoices) -> do
        tx <- choose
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
        (remaining, vm'', eventDiffs'') <- go (made + 1 :: Int) vm' (tx:executedSoFar) eventDiffs' remainingChoices
        pure ((tx, result) : remaining, vm'', eventDiffs'')

-- | See if one of the invariants fails in this state, for a worker with the rule
-- 'invariants'. The call changes nothing and nobody counts it, but it is the
-- last one of the failing sequence. Those that failed before are not asked.
-- Says whether one failed.
askInvariants
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete -- ^ after setUp
  -> VM Concrete
  -> [Tx] -- ^ the calls that led there, the last one first
  -> m Bool
askInvariants vm0 vm soFar = do
  env <- ask
  slot <- gets (.covSlot)
  core <- gets (.core)
  updateAndSeeFailures $ \test -> case (test.testType, test.state) of
    (AssertionTest OnAssertion signature@(name, _) addr, Open) | Just how <- failsOn env.world core signature -> do
      let question = basicTx name [] (env.cfg.testConf.testSender addr) addr env.cfg.txConf.txGas (0, 0)
          whole = reverse $ question : soFar
      (_, after) <- execQuestion (env.coverageSlots V.! slot) vm question
      updated <- updateOpenTest vm0 after whole test { testType = AssertionTest how signature addr }
      forM_ env.breakCollector $ \collector -> collectBreak collector vm0 after.logs whole question after
      pure updated
    _ -> pure Nothing

-- | If this function is an invariant for a worker of this kind, what of it is a failure.
failsOn :: World -> CoreKind -> SolSignature -> Maybe FailsOn
failsOn world core signature = case core of
  Medusish | Set.member signature world.medusaFunctions.properties -> Just OnRevertOrFalse
  _ -> Nothing

-- | The test for the assertions of one function cannot fail after a call of a
-- function with another name. Saying so here saves every such test a hash of
-- its signature after every call, which was most of the time of a cheap call
-- in a contract with many functions.
otherFunction :: Maybe TxCall -> EchidnaTest -> Bool
otherFunction (Just (SolCall (called, _))) test
  | AssertionTest OnAssertion (name, _) _ <- test.testType = called /= name
otherFunction _ _ = False

-- | Update tests based on the return value from the given function.
-- Nothing skips the update.
updateTests
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => (EchidnaTest -> m (Maybe EchidnaTest))
  -> m ()
updateTests = void . updateAndSeeFailures

-- | 'updateTests', and whether a test that was open is not any more.
updateAndSeeFailures
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => (EchidnaTest -> m (Maybe EchidnaTest))
  -> m Bool
updateAndSeeFailures f = do
  testRefs <- asks (.testRefs)
  foldM (\failed testRef -> do
    test <- liftIO $ readIORef testRef
    f test >>= \case
      Just test' -> do
        liftIO $ writeIORef testRef test'
        pure $! failed || isOpen test && not (isOpen test')
      Nothing -> pure failed) False testRefs

findFailedTests
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => m [EchidnaTest]
findFailedTests = do
  testRefs <- asks (.testRefs)
  tests <- liftIO $ traverse readIORef testRefs
  pure $ filter didFail tests

-- | Update an open test after checking if it is falsified by the 'reproducer'
updateOpenTest
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => VM Concrete -- ^ VM before the potential reproducer
  -> VM Concrete -- ^ VM after applying potential reproducer
  -> [Tx] -- ^ potential reproducer
  -> EchidnaTest
  -> m (Maybe EchidnaTest)
updateOpenTest vm0 fastVm reproducer test = do
  case test.state of
    Open -> do
      slots <- asks (.coverageSlots)
      slot <- gets (.covSlot)
      (vm, testValue, vm') <- confirmed =<< checkETestWith (execQuestion (slots V.! slot)) test fastVm
      recordAnswer reproducer test vm testValue vm'
    _ ->
      -- not an open test, skip
      pure Nothing
  where
  -- What evm2 found counts only when hevm ends the whole sequence the same way.
  confirmed (value, vm') = do
    engine <- asks (.evm2)
    let found = case value of
          BoolValue ok -> not ok
          IntValue _ -> True
          _ -> False
    case engine of
      Just evm2 | found && better value -> do
        env <- ask
        (hevm, answer) <- liftIO $ askHevm env vm0 reproducer $ \vm -> (vm,) <$> checkETest test vm
        let says v end = "value " <> show v <> ", " <> describeFailure (failedCall env.dapp end.logs end)
            dispute hevmSays = liftIO $ keepFirst env evm2 Dispute
              { cause = "hevm does not confirm the failure of " <> show test.testType
              , says = ["evm2: " <> says value vm', "hevm: " <> hevmSays], vm0, txs = reproducer, hevm, fast = Nothing }
        case answer of
          Left why -> (fastVm, NoValue, vm') <$ dispute why
          Right (vm, (value', vm'')) -> do
            unless (value' == value) $ dispute (says value' vm'')
            pure (vm, value', vm'')
      _ -> pure (fastVm, value, vm')
  better value = case (value, test.value) of
    (IntValue new, IntValue old) -> new > old
    _ -> True

-- | What the answer of an open test changes: a failure or a better value.
recordAnswer
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => [Tx] -- ^ potential reproducer
  -> EchidnaTest
  -> VM Concrete -- ^ VM after the reproducer
  -> TestValue
  -> VM Concrete -- ^ VM after the check
  -> m (Maybe EchidnaTest)
recordAnswer reproducer test vm testValue vm' = do
  let result = getResultFromVM vm'
  case testValue of
    BoolValue False -> do
      workerId <- Just <$> gets (.workerId)
      let test' = test { Test.state = Large 0
                       , reproducer
                       , vm = Just (compactVMForReport vm)
                       , result
                       , workerId
                       }
      pushWorkerEvent (TestFalsified (test' { Test.vm = Nothing }))
      asks (.breakCollector) >>= mapM_ (\collector -> collectFalsified collector vm test')
      pure $ Just test'

    IntValue value' | value' > value -> do
      let test' = test { reproducer
                       , value = IntValue value'
                       , vm = Just (compactVMForReport vm)
                       , result
                       }
      pushWorkerEvent (TestOptimized (test' { Test.vm = Nothing }))
      pure $ Just test'
      where
      value =
        case test.value of
          IntValue x -> x
          -- TODO: fix this with proper types
          _ -> error "Invalid type of value for optimization"

    _ ->
      -- no luck with fuzzing this time
      pure Nothing
