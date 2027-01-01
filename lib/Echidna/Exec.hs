{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE GADTs #-}

module Echidna.Exec
  ( execTx
  , execTxOrThrow
  , asReverted
  , execTxWithCov
  , execQuestion
  , execQuestions
  , execTxWithCovObserving
  , execTxForWorker
  , initialVM
  , pattern Reversion
  , resetTxTransientState
  , clearTxBookkeeping
  , setHevmTracesEnabled
  ) where

import Control.Monad (forM, void, when)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Reader (MonadReader, ReaderT, ask, asks, runReaderT)
import Control.Monad.ST (ST, stToIO, RealWorld)
import Control.Monad.State.Strict (MonadState(get, put), StateT(..), execState, MonadIO(liftIO), gets, modify', execStateT)
import Data.Bits
import Data.ByteString qualified as BS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', readIORef, newIORef, writeIORef)
import Data.Primitive.PrimArray (indexPrimArray)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, fromJust, isJust, isNothing)
import Data.Primitive.PrimArray (readPrimArray)
import Data.Primitive.PrimVar (fetchAddInt)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector qualified as V
import Optics.Core
import Optics.State.Operators
import System.Environment (lookupEnv, getEnvironment)
import System.Process qualified as P
import UnliftIO.Exception (fromException, tryAny)

import EVM (bytecode, replaceCodeOfSelf, loadContract, exec1, clearTStorages, currentContract)
import EVM.ABI
import EVM.Dapp (DappInfo(..))
import EVM.Exec (exec, vmForEthrunCreation)
import EVM.Fetch qualified
import EVM.Format (hexText, showTraceTree)
import EVM.GetCode qualified as GetCode
import EVM.Solidity (SolcContract(..))
import EVM.Types hiding (Env, Gas)

import Echidna.Errors (noteUnexpectedError)
import Echidna.Events (emptyEvents)
import Echidna.Evm2 (askAll, askEvm2, callEvm2, callName, countsIn, entryLike, judgeIn, judgedBy, noteCompared, noteGas, noteRefused, revertedTo, sameOutcome, tellResult, workerOf)
import Echidna.Evm2.Precompiles (hevmSettings)
import Echidna.Onchain (safeFetchContractFrom, safeFetchSlotFrom, showError)
import Echidna.Coverage.HitCounts (beginTx, commitTx, recordPc, slotEntryFor, unitBytes)
import Echidna.SourceMapping (codeProgram, codeTypeOf, lookupUsingCodehashOrInsert)
import Echidna.SymExec.Symbolic (forceBuf, forceWord)
import Echidna.Transaction
import Echidna.Types (ExecException(..), fromEVM, emptyAccount)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (Env(..), EConfig(..), UIConf(..), OperationMode(..), OutputFormat(Text))
import Echidna.Types.Coverage (CovEntry(..), CovSlot(..), SlotEntry, isJumpOp, newCovEntry, recordEdge)
import Echidna.Types.Coverage.Atomic (fetchOrPrimArray, ptrEq)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (KindCoverage(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (TxConf(..), TxCall(..), Tx(call, dst, delay, gasprice), TxResult(..), initialTimestamp, initialBlockNumber, getResult)
import Echidna.Types.Worker qualified as Worker
import Echidna.Utility (firstLine, getTimestamp, timePrefix)
import Echidna.Worker (pushCampaignEvent)

-- | Broad categories of execution failures: reversions, illegal operations, and ???.
data ErrorClass = RevertE | IllegalE | UnknownE

-- | Given an execution error, classify it. Mostly useful for nice @pattern@s ('Reversion', 'Illegal').
classifyError :: EvmError -> ErrorClass
classifyError = \case
  OutOfGas _ _         -> RevertE
  Revert _             -> RevertE
  UnrecognizedOpcode _ -> RevertE
  StackLimitExceeded   -> RevertE
  StackUnderrun        -> IllegalE
  BadJumpDestination   -> IllegalE
  IllegalOverflow      -> RevertE
  AssumeCheatFailed    -> RevertE
  _                    -> UnknownE

-- | Extracts the 'Query' if there is one.
getQuery :: VMResult Concrete -> Maybe (Query Concrete)
getQuery (HandleEffect (Query q)) = Just q
getQuery _ = Nothing

-- | Matches execution errors that just cause a reversion.
pattern Reversion :: VMResult Concrete
pattern Reversion <- VMFailure (classifyError -> RevertE)

-- | Matches execution errors caused by illegal behavior.
pattern Illegal :: VMResult Concrete
pattern Illegal <- VMFailure (classifyError -> IllegalE)

-- | Given an execution error, throw the appropriate exception.
-- Also optionally takes a DappInfo and VM, which are used to show the stack trace.
vmExcept :: MonadThrow m => Maybe (DappInfo, VM Concrete) -> EvmError -> m ()
vmExcept traceInfo e =
  let trace = uncurry showTraceTree <$> traceInfo
  in throwM $
    case VMFailure e of {Illegal -> IllegalExec e; _ -> UnknownFailure e trace}

execTxWith
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => m (VMResult Concrete)
  -> Tx
  -> m (VMResult Concrete)
execTxWith executeTx tx = do
  vm <- get
  if hasSelfdestructed vm tx.dst then
    pure $ VMFailure (Revert (ConcreteBuf ""))
  else do
    config <- asks (.cfg)
    #config % #traceEnabled .= config.allEvents
    when (not config.allEvents) $ #traces .= emptyEvents
    vmBeforeTx <- get
    setupTx tx
    case tx.call of
      NoCall -> pure $ VMSuccess (ConcreteBuf "")
      _ -> do
        #env % #contracts %= Map.map rememberStorage
        ready <- get
        vmResult <- runFully
        -- hevm adds the gas of an inner call to `burned` once for every level
        -- of calls around it. What is left of the gas counts it once.
        modify' $ \end -> end { burned = ready.burned + (ready.state.gas - min ready.state.gas end.state.gas) }
        when (tx.gasprice /= 0) takeGasMoneyBack
        handleErrorsAndConstruction vmResult vmBeforeTx
        fromEVM clearTStorages
        pure vmResult
  where
  -- What a slot held when the transaction began decides what a write costs.
  rememberStorage c
    | ptrEq c.origStorage c.storage = c
    | otherwise = c { origStorage = c.storage } :: Contract
  -- At the end hevm pays the sender for the gas that was not used. No money was
  -- taken for gas before, so senders would get richer with every call.
  takeGasMoneyBack = do
    vm <- get
    let used = vm.tx.gaslimit - vm.state.gas
        refunds = min (used `quot` 5) (sum $ snd <$> vm.tx.subState.refunds)
        paid = fromIntegral (vm.tx.gaslimit - max (used - refunds) vm.tx.txdataFloorGas) * vm.tx.gasprice
    #env % #contracts % ix vm.tx.origin % #balance %= \balance -> Lit (forceWord balance - paid)
  runFully = do
    config <- asks (.cfg)
    -- TODO: Is the latest block a good default? It makes fuzzing hard to reproduce. Rethink this.
    let rpcBlock = maybe EVM.Fetch.Latest (EVM.Fetch.BlockNumber . fromIntegral) config.rpcBlock

    vmResult <- executeTx
    -- For queries, we halt execution because the VM needs some additional
    -- information from the outside. We provide this information and resume
    -- the execution by recursively calling `runFully`.
    case getQuery vmResult of
      -- A previously unknown contract is required
      Just q@(PleaseFetchContract addr _ continuation) -> do
        --logMsg $ "INFO: Performing RPC: " <> show q
        case rpcUrls config of
          [] -> do
            --logMsg $ "ERROR: Requested RPC but it is not configured: " <> show q
            -- TODO: How should we fail here? RPC is not configured but VM
            -- wants to fetch
            fromEVM (continuation emptyAccount)
          urls -> do
            session <- asks (.fetchSession)
            built <- asks (.forkContracts)
            waits <- asks (.rpcWaits)
            ret <- liftIO $ safeFetchContractFrom waits built session rpcBlock urls addr
            case ret of
              EVM.Fetch.FetchSuccess contract _ -> do
                fromEVM (continuation contract)
              EVM.Fetch.FetchFailure _ -> do
                fromEVM (continuation emptyAccount)
              EVM.Fetch.FetchError e -> do
                error $ "ERROR: Failed to fetch contract: " <> show q <> " " <> T.unpack e
        runFully -- resume execution

      -- A previously unknown slot is required
      Just q@(PleaseFetchSlot addr slot continuation) -> do
        case rpcUrls config of
          [] -> do
            --logMsg $ "ERROR: Requested RPC but it is not configured: " <> show q
            -- Use the zero slot
            fromEVM (continuation 0)
          urls -> do
            session <- asks (.fetchSession)
            waits <- asks (.rpcWaits)
            ret <- liftIO $ safeFetchSlotFrom waits session rpcBlock urls addr slot
            case ret of
              EVM.Fetch.FetchSuccess value status -> do
                -- Log only in text mode, ignoring quiet flag as this is important info
                when (status == EVM.Fetch.Fresh) $ logMsg $ "Fetched new slot: " <> show q
                -- shards run unattended for a long time, and these fill their logs
                when (status == EVM.Fetch.Cached && isNothing config.clusterConf) $ logMsg $ "Using cached slot value: " <> show q
                fromEVM (continuation value)
              EVM.Fetch.FetchFailure _ -> do
                fromEVM (continuation 0)
              EVM.Fetch.FetchError e -> do
                error $ "ERROR: Failed to fetch slot: " <> show q <> " " <> T.unpack e
        runFully -- resume execution

      -- Execute a FFI call
      Just (PleaseDoFFI (cmd : args) envs continuation) -> do
        existingEnv <- liftIO getEnvironment
        let mergedEnv = Map.toList $ Map.union envs $ Map.fromList existingEnv
        let process = (P.proc cmd args) { P.env = Just mergedEnv }
        (_, stdout, _) <- liftIO $ P.readCreateProcessWithExitCode process ""
        let encodedResponse = encodeAbiValue $
              AbiTuple (V.fromList [AbiBytesDynamic . hexText . T.strip . T.pack $ stdout])
        fromEVM (continuation encodedResponse)
        runFully

      Just (PleaseReadEnv var continuation) -> do
        value <- liftIO $ lookupEnv var
        fromEVM (continuation $ fromMaybe "" value)
        runFully -- resume execution

      Just (PleaseGetCode artifactRef continuation) -> do
        res <- liftIO $ GetCode.getCodeFromEnv GetCode.PreferEchidna artifactRef
        fromEVM (continuation res)
        runFully -- resume execution

      -- No queries to answer, the tx is fully executed and the result is final
      _ -> pure vmResult

  -- | Handles reverts, failures and contract creations that might be the result
  -- (`vmResult`) of executing transaction `tx`.
  handleErrorsAndConstruction vmResult vmBeforeTx = case (vmResult, tx.call) of
    (Reversion, _) -> do
      tracesBeforeVMReset <- gets (.traces)
      -- evaluated, or the state after the call would keep the one at its end
      !logsBeforeVMReset <- gets (.logs)
      !codeContractBeforeVMReset <- gets (.state.codeContract)
      !calldataBeforeVMReset <- gets (.state.calldata)
      !callvalueBeforeVMReset <- gets (.state.callvalue)
      burnedGas <- gets (.burned)
      -- If a transaction reverts reset VM to state before the transaction.
      put vmBeforeTx
      -- Re-apply the time/block advancement from the transaction's delay.
      -- Time doesn't go backwards on revert, only EVM state does.
      #block %= \b -> advanceBlock b tx.delay
      -- Undo reset of some of the VM state.
      -- Otherwise we'd lose all information about the reverted transaction like
      -- contract address, calldata, result, traces and logs. The assertion checks
      -- read the logs, so an AssertionFailed event has to survive the revert.
      #result ?= vmResult
      #state % #calldata .= calldataBeforeVMReset
      #state % #callvalue .= callvalueBeforeVMReset
      #traces .= tracesBeforeVMReset
      #logs .= logsBeforeVMReset
      #state % #codeContract .= codeContractBeforeVMReset
      #burned .= burnedGas
    (VMFailure x, _) -> do
      dapp <- asks (.dapp)
      vm <- get
      vmExcept (Just (dapp, vm)) x
    (VMSuccess (ConcreteBuf bytecode'), SolCreate _) -> do
      -- Handle contract creation.
      #env % #contracts % at (LitAddr tx.dst) % _Just % #code .= InitCode mempty mempty
      fromEVM $ replaceCodeOfSelf (RuntimeCode (ConcreteRuntimeCode bytecode'))
      modify' $ execState $ loadContract (LitAddr tx.dst)
    _ -> pure ()

  rpcUrls config = maybe [] (: config.fallbackRpcUrls) config.rpcUrl

logMsg :: (MonadIO m, MonadReader Env m) => String -> m ()
logMsg msg = do
  cfg <- asks (.cfg)
  operationMode <- asks (.cfg.uiConf.operationMode)
  when (operationMode == NonInteractive Text && not cfg.solConf.quiet) $ liftIO $ do
    time <- timePrefix <$> getTimestamp
    putStrLn $ time <> msg

-- | Execute a transaction "as normal". One that hevm cannot run counts as reverted.
execTx
  :: (MonadIO m, MonadReader Env m)
  => VM Concrete
  -> Tx
  -> m (VMResult Concrete, VM Concrete)
execTx vm tx = do
  ((result, ()), vm') <- runStateT (unlessHevmStops () tx $ (, ()) <$> StateT (`execTxOrThrow` tx)) vm
  pure (result, vm')

-- | 'execTx' for those who have to know that hevm cannot run it: a deployment,
-- and a comparison of the engines.
execTxOrThrow
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> Tx
  -> m (VMResult Concrete, VM Concrete)
execTxOrThrow vm tx = do
  noted <- asks (.slotsRead)
  (res, vm') <- runStateT (execTxWith (maybe (fromEVM (exec hevmSettings)) execNoting noted) tx) (resetTxTransientState vm)
  pure (res, clearTxBookkeeping vm')
  where
  -- the same as EVM.exec
  execNoting noted = get >>= \now -> case now.result of
    Just r -> pure r
    Nothing -> liftIO (noteSlot noted now) >> fromEVM (exec1 hevmSettings) >> execNoting noted

-- | Note the storage slot that the next instruction reads, if it is an SLOAD.
noteSlot :: IORef (Set.Set (Addr, W256)) -> VM Concrete -> IO ()
noteSlot noted vm = case (vm.state.contract, vm.state.stack) of
  (LitAddr addr, Lit slot : _) | instruction == Just 0x54 -> modifyIORef' noted $ Set.insert (addr, slot)
  _ -> pure ()
  where
  instruction = case vm.state.code of
    RuntimeCode (ConcreteRuntimeCode code) -> BS.indexMaybe code vm.state.pc
    InitCode code _ -> BS.indexMaybe code vm.state.pc
    _ -> Nothing

resetTxTransientState :: VM Concrete -> VM Concrete
resetTxTransientState vm =
  (clearTxBookkeeping vm) { logs = [] }

clearTxBookkeeping :: VM Concrete -> VM Concrete
clearTxBookkeeping vm =
  vm { pathsVisited = mempty
     , iterations = mempty
     , constraints = mempty
     , keccakPreImgs = mempty
     }

-- | What a contract returns for each calldata, called from this sender in the
-- same state. 'Nothing' when it does more than return, 'execQuestion' has to
-- run it.
execQuestions :: (MonadIO m, MonadReader Env m) => CovSlot -> VM Concrete -> Addr -> Addr -> [BS.ByteString] -> m [Maybe BS.ByteString]
execQuestions slot vm sender target questions = do
  env <- ask
  case env.evm2 of
    Just evm2 | env.cfg.campaignConf.engine == FastEvm, not (null questions) ->
      liftIO $ askAll env evm2 slot vm sender target env.cfg.txConf.txGas questions
    _ -> pure $ Nothing <$ questions

-- | Run a call whose changes nobody needs, only its answer, in evm2 if it can.
execQuestion
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => CovSlot -- ^ of the fuzz worker that asks
  -> VM Concrete
  -> Tx
  -> m (VMResult Concrete, VM Concrete)
execQuestion slot vm tx = do
  env <- ask
  fast <- maybe (pure Nothing) (\evm2 -> liftIO $ askEvm2 env evm2 slot (resetTxTransientState vm) tx) env.evm2
  case (fast, env.evm2) of
    (Just (r, after), Just evm2) | env.cfg.campaignConf.engine == CompareEngines -> do
      (r', after') <- execTx vm tx
      -- evm2 took the changes back
      liftIO $ noteCompared evm2 tx False $ sameOutcome (r, after) (r', after' { env = after.env })
      pure (r', after')
    (Just (r, after), _) -> pure (r, clearTxBookkeeping after)
    _ -> execTx vm tx

setHevmTracesEnabled :: Bool -> VM Concrete -> VM Concrete
setHevmTracesEnabled enabled vm =
  vm { config = vm.config { traceEnabled = enabled } }

-- | A type alias for the context we carry while executing instructions:
-- whether new coverage was found, and the last covered location.
type CoverageContext = (Bool, Maybe (CovEntry, Int))

-- | The coverage entry of the code being executed, looked up once per
-- contract switch rather than once per instruction. The executing code only
-- changes at call boundaries, so nearly every step reuses it.
data CoverageCache = CoverageCache
  { code     :: ContractCode
    -- ^ the key: the code executing at the previous step. Coverage is keyed
    -- by codehash, so equal code means the same entry whatever the address.
    -- The 'Eq' short-circuits to a pointer comparison of the underlying
    -- 'BS.ByteString' when it is the same object, which the loop maintains
    -- by storing the current step's code on every hit.
  , covEntry :: Maybe CovEntry
    -- ^ its coverage entry, if it has any code at all
  , ofKinds  :: [CovEntry]
    -- ^ the same for each coverage of 'judgedBy'
  , hit      :: Maybe (SlotEntry, Int)
    -- ^ the slot's hit-count state for the unit and its index in the slot,
    -- when the unit is eligible for hit counts
  }

-- | Execute a transaction, logging coverage at every step.
execTxWithCov
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => CovSlot -- ^ private coverage slot of the calling agent
  -> Tx
  -> m (VMResult Concrete, Bool)
execTxWithCov = execTxWithCovObserving (const $ pure ())

-- | Like 'execTxWithCov', and also shows the VM each time execution stops: at a
-- query, before it is answered, and at the end, before a revert is undone. It
-- throws an error when hevm cannot run the call, the minimizer relies on that.
execTxWithCovObserving
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => (VM Concrete -> IO ())
  -> CovSlot
  -> Tx
  -> m (VMResult Concrete, Bool)
execTxWithCovObserving = execTxUsing execTxInHevm

-- | The same for a fuzz worker: a call that hevm cannot run counts as reverted.
execTxForWorker
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => (VM Concrete -> IO ())
  -> CovSlot
  -> Tx
  -> m (VMResult Concrete, Bool)
execTxForWorker = execTxUsing $ \kinds observe slot tx -> unlessHevmStops False tx $ execTxInHevm kinds observe slot tx

-- | Run something in hevm that hevm may not be able to run, because it lacks an
-- instruction or a precompiled contract, or cannot reach the chain. No fuzz
-- worker may end with that: the arguments of any suite can lead there. The call
-- then counts as reverted. It is told at the 1st, 10th, 100th... time, and the
-- status line has their number. hevm says so with an 'ExecException'. Any other
-- error is a mistake somewhere, and too many of these end the campaign.
unlessHevmStops
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m)
  => a -- ^ what else it gives then
  -> Tx
  -> StateT (VM Concrete) (ReaderT Env IO) (VMResult Concrete, a)
  -> m (VMResult Concrete, a)
unlessHevmStops nothing tx act = do
  env <- ask
  vm <- get
  liftIO (tryAny $ runReaderT (runStateT act vm) env) >>= \case
    Right (r, vm') -> r <$ put vm'
    Left e -> do
      (result, after) <- asReverted vm tx
      put after
      liftIO $ do
        n <- atomicModifyIORef' env.hevmStopped $ \n -> (n + 1, n + 1)
        when (n `elem` takeWhile (<= n) (iterate (* 10) 1)) $ pushCampaignEvent env $ Worker.Failure $
          "hevm cannot run a call, it counts as reverted (" <> show n <> "): " <> callName tx <> ", " <> firstLine (showError env e)
        when (isNothing $ fromException @ExecException e) $ noteUnexpectedError env "hevm call failed" e
      pure (result, nothing)

-- | A call that hevm cannot run, as if it had reverted.
asReverted :: MonadIO m => VM Concrete -> Tx -> m (VMResult Concrete, VM Concrete)
asReverted vm tx = do
  ready <- liftIO $ execStateT (setupTx tx) vm
  let result = VMFailure (Revert (ConcreteBuf ""))
  pure (result, revertedTo vm ready result)

-- | Run a call in evm2, or else like this in hevm.
execTxUsing
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => ([KindCoverage] -> (VM Concrete -> IO ()) -> CovSlot -> Tx -> m (VMResult Concrete, Bool))
  -> (VM Concrete -> IO ())
  -> CovSlot
  -> Tx
  -> m (VMResult Concrete, Bool)
execTxUsing inHevm observe slot tx = do
  env <- ask
  case env.evm2 of
    Nothing -> inHevm [] observe slot tx
    Just evm2 -> do
      vm <- get
      let judge = judgeIn env evm2 slot
          entryOf contract = (.covEntry) <$> lookupContractCoverage env slot contract (RuntimeCode (ConcreteRuntimeCode ""))
      fast <- liftIO $ callEvm2 env evm2 (workerOf evm2 slot.slotIx) (countsIn env slot) judge entryOf tx vm
      case fast of
        Left why -> do
          when (slot.slotIx < V.length env.coverageSlots - 1) $ liftIO $ noteRefused evm2 why
          kinds <- liftIO $ judgedBy env evm2 slot vm
          (r, grew) <- inHevm kinds observe slot tx
          liftIO $ tellResult evm2 slot r
          pure (r, grew)
        Right (end, r, after, grew)
          | env.cfg.campaignConf.engine == CompareEngines -> do
              (r', grew') <- inHevm [] observe slot tx
              vm' <- get
              liftIO $ noteCompared evm2 tx grew' $ sameOutcome (r, after) (r', vm')
              liftIO $ noteGas evm2 tx (after.burned - vm.burned) (vm'.burned - vm.burned)
              -- Go on with evm2's end, so that the machine keeps its state and
              -- a mistake in it shows in one of the next calls.
              put after
              -- hevm knows nothing of the kinds of workers
              pure (r', grew || isNothing judge && grew')
          | otherwise -> do
              liftIO $ observe end
              put after
              pure (r, grew)

-- | Execute a call in hevm, logging coverage at every step. With the coverage of
-- a kind of worker it is marked there too, and the call is new when it is new to the first.
execTxInHevm
  :: (MonadIO m, MonadState (VM Concrete) m, MonadReader Env m, MonadThrow m)
  => [KindCoverage]
  -> (VM Concrete -> IO ())
  -> CovSlot
  -> Tx
  -> m (VMResult Concrete, Bool)
execTxInHevm kinds observe slot tx = do
  env <- ask

  liftIO $ beginTx slot
  covContextRef <- liftIO $ newIORef (False, Nothing)

  modify' (setHevmTracesEnabled False)
  r <- execTxWith (execCov env covContextRef) tx
  modify' (setHevmTracesEnabled False)

  (grew, lastLoc) <- liftIO $ readIORef covContextRef

  -- Record the transaction result at the last executed location. Seeing a
  -- new result there counts as new coverage; the old value returned by the
  -- atomic OR says whether this worker was the first to see it.
  grew' <- liftIO $ case lastLoc of
    Just (entry, pc) -> do
      let txResultBit = fromEnum $ getResult r
          newIn e = not . (`testBit` txResultBit) <$> fetchOrPrimArray e.bits (2 * pc + 1) (bit txResultBit)
      new <- newIn entry
      firstOr new <$> traverse (\own -> newIn =<< entryLike own entry) kinds
    _ -> pure False

  -- Only now, with the bits published, fold the transaction's hit counts into
  -- the slot's permanent counts; a failure to do so never affects coverage.
  liftIO $ commitTx slot (failed r)

  pure (r, grew || grew')
  where
    failed r = case getResult r of
      ReturnTrue -> False
      ReturnFalse -> False
      Stop -> False
      _ -> True
    -- the same as EVM.exec but collects coverage, will stop on a query
    execCov env covContextRef = do
      vm <- get
      -- The context survives across calls: execution resumes here after
      -- answering a query, and the last location must span the whole tx.
      ctx <- liftIO $ readIORef covContextRef
      (r, vm', ctx') <- liftIO $ loop Nothing ctx vm
      liftIO $ writeIORef covContextRef ctx'
      liftIO $ observe vm'
      put vm'
      pure r
      where
      -- | Repeatedly exec a step and add coverage until we have an end result
      loop
        :: Maybe CoverageCache -> CoverageContext -> VM Concrete
        -> IO (VMResult Concrete, VM Concrete, CoverageContext)
      loop cache !ctx !vm = case vm.result of
        Nothing -> do
          (cache', ctx') <- addCoverage env kinds slot cache ctx vm
          vm' <- stepVM vm
          loop (Just cache') ctx' vm'
        Just r -> pure (r, vm, ctx)

      -- | Execute one instruction on the EVM
      stepVM :: VM Concrete -> IO (VM Concrete)
      stepVM = case env.slotsRead of
        Nothing -> step
        Just noted -> \vm -> noteSlot noted vm >> step vm
      step = stToIO . execStateT (exec1 hevmSettings)

-- | What is new to the first coverage of the worker's kind, or else to that of all.
firstOr :: Bool -> [Bool] -> Bool
firstOr = foldr const

-- | Add current location to the CoverageMap
addCoverage
  :: Env -> [KindCoverage] -> CovSlot -> Maybe CoverageCache -> CoverageContext -> VM Concrete
  -> IO (CoverageCache, CoverageContext)
addCoverage env kinds slot cache ctx@(grew, lastLoc) !vm = do
  cache'@CoverageCache{covEntry, ofKinds, hit} <- case cache of
    -- Hit: keep this step's code object so the next comparison is a
    -- pointer check even if we just switched to a contract whose code is
    -- equal but not the same object (a clone).
    Just c | c.code == vm.state.code ->
      pure $ if ptrEq c.code vm.state.code then c
             else CoverageCache { code = vm.state.code, covEntry = c.covEntry, ofKinds = c.ofKinds, hit = c.hit }
    _ -> do
      found <- lookupCoverage env slot vm
      own <- sequence [ entryLike coverage entry | coverage <- kinds, Just entry <- [found.covEntry] ]
      pure (found { ofKinds = own } :: CoverageCache)

  ctx' <- case covEntry of
    Nothing -> pure ctx
    Just entry -> do
      let pc = vm.state.pc
          depth = length vm.frames
      -- The loop observes `pc == len` right before hevm's implicit STOP, and a
      -- truncated PUSH can leave pc past the end; neither is a location.
      if pc >= entry.len then pure ctx else do
        -- Hit counts: a private, cache-hot counter per pc, folded into the
        -- permanent counts when the transaction completes.
        case hit of
          Just (se, hitIx) -> recordPc slot se hitIx pc
          Nothing -> pure ()
        -- Edge coverage: landing here right after a JUMP/JUMPI of this same
        -- unit is the edge (previous pc, pc). Frame changes never qualify,
        -- since the previous instruction is then a call or a return.
        let edgeIn e counter = case (e.edges, lastLoc) of
              (Just bm, Just (prevEntry, prevPc))
                | ptrEq prevEntry entry && isJumpOp (indexPrimArray entry.code prevPc) ->
                    recordEdge counter bm prevPc pc
              _ -> pure False
        grewEdge <- edgeIn entry env.coverageEdgePoints
        -- Forced at every step: left alone, each instruction keeps a thunk
        -- alive until the call ends, and a long setUp fills the memory.
        grewDepth <- newDepth entry pc depth $ void $ fetchAddInt env.coveragePoints 1
        let !grewCommon = grewEdge || grewDepth
        grewOwn <- forM (zip kinds ofKinds) $ \(coverage, own) -> do
          ownEdge <- edgeIn own coverage.edgeCount
          (ownEdge ||) <$> newDepth own pc depth (pure ())
        let !grewNow = grew || firstOr grewCommon grewOwn
        pure (grewNow, Just (entry, pc))

  pure (cache', ctx')
  where
  -- Whether the instruction is new to this coverage at this call depth
  newDepth entry pc depth firstTime = do
    depths <- readPrimArray entry.bits (2 * pc)
    if depth < 64 && not (depths `testBit` depth)
      then do
        -- Rare path: publish the depth bit, and the Stop bit that marks
        -- the pc as executed for the report. The old value tells whether
        -- this worker set the depth bit first.
        old <- fetchOrPrimArray entry.bits (2 * pc) (bit depth)
        _ <- fetchOrPrimArray entry.bits (2 * pc + 1) (bit (fromEnum Stop))
        -- A pc counts as a new unique instruction exactly once.
        when (old == 0) firstTime
        pure $ not (old `testBit` depth)
      else pure False

-- | Find (or create) the coverage entry of the contract being executed, and
-- the slot's hit-count state for it
lookupCoverage :: Env -> CovSlot -> VM Concrete -> IO CoverageCache
lookupCoverage env slot vm =
  let contract = fromMaybe (error "no contract information on coverage") $ currentContract vm
  in lookupContractCoverage env slot contract vm.state.code

lookupContractCoverage :: Env -> CovSlot -> Contract -> ContractCode -> IO CoverageCache
lookupContractCoverage env slot contract executing = do
  let covRef = case contract.code of
        InitCode _ _ -> env.coverageRefInit
        _ -> env.coverageRefRuntime

  -- Hit-count eligibility is decided once per unit, here, and charged to the
  -- shared budget. Two agents may build the same unit at once; the one whose
  -- entry loses the insertion race refunds its reservation.
  built <- newIORef Nothing
  maybeEntry <- lookupUsingCodehashOrInsert env.codehashMap contract env.dapp covRef $ \key -> do
    let
      -- All clones of one implementation share the entry, and one contract
      -- with all its constructor arguments: it is as long as the program,
      -- without the data of the one that came first.
      program = codeProgram contract
      size = case contract.code of
        _ | Just bytes <- program -> BS.length bytes
        InitCode b _ -> BS.length b
        _ -> BS.length . forceBuf . fromJust . view bytecode $ contract
      -- The key is a compile-time hash, so it finds its contract in the dapp
      -- unless the code is unknown to the build, in which case it owns itself.
      owner = maybe key ((.runtimeCodehash) . snd) $ Map.lookup key env.dapp.solcByHash
    if size == 0 then pure Nothing else do
      eligible <- reserveHitCounts env size
      let bytes = case contract.code of
            _ | isJust program -> program
            InitCode b _ -> Just b
            RuntimeCode (ConcreteRuntimeCode b) -> Just b
            _ -> Nothing
      entry <- newCovEntry (codeTypeOf contract) key owner eligible env.cfg.campaignConf.coverageEdges bytes contract.opIxMap size
      writeIORef built (Just entry)
      pure (Just entry)
  ours <- readIORef built
  case (ours, maybeEntry) of
    (Just mine, Just winner) | not (ptrEq mine winner) && mine.countsEligible ->
      void $ fetchAddInt env.hitCountUsed (negate (hitCountCost env mine.len))
    _ -> pure ()

  hit <- case maybeEntry of
    Just entry | entry.countsEligible -> Just <$> slotEntryFor slot entry
    _ -> pure Nothing

  pure CoverageCache { code = executing, covEntry = maybeEntry, ofKinds = [], hit }

-- | Worst-case payload every slot may allocate for a unit of this length.
hitCountCost :: Env -> Int -> Int
hitCountCost env len = V.length env.coverageSlots * unitBytes len

-- | Reserve the unit's hit-count payload from the budget; units above 2^20
-- bytes of code are never counted (that bounds the masked commit walk).
reserveHitCounts :: Env -> Int -> IO Bool
reserveHitCounts env len
  | len > 2 ^ (20 :: Int) || env.hitCountBudget <= 0 = pure False
  | otherwise = do
      let cost = hitCountCost env len
      used <- fetchAddInt env.hitCountUsed cost
      if used + cost <= env.hitCountBudget then pure True else do
        void $ fetchAddInt env.hitCountUsed (negate cost)
        pure False

initialVM :: Bool -> ST RealWorld (VM Concrete)
initialVM ffi = do
  vm <- vmForEthrunCreation mempty
  pure $ vm & #block % #timestamp .~ Lit initialTimestamp
            & #block % #number .~ Lit initialBlockNumber
            & #env % #contracts .~ mempty -- fixes weird nonce issues
            & #config % #allowFFI .~ ffi
