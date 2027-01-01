module Echidna.UI.Report where

import Control.Monad (forM)
import Control.Monad.Reader (MonadReader, MonadIO (liftIO), asks, ask, runReaderT)
import Data.Foldable (toList)
import Data.IORef (readIORef, atomicModifyIORef')
import Data.Function (on)
import Data.List (intercalate, isPrefixOf, nub, nubBy)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromJust, fromMaybe, isNothing, mapMaybe)
import Data.Primitive.PrimVar (atomicReadInt)
import Data.Text (Text, unpack)
import Data.Text qualified as T
import Data.Time (LocalTime)
import Optics

import EVM.Format (showTraceTree, contractNamePart)
import EVM.Solidity (SolcContract(..))
import EVM.Types (W256, VM(labels), VMType(Concrete), Addr, Expr (LitAddr), Contract(..))

import Echidna.ABI (GenDict(..), encodeSig)
import Echidna.Cluster.Breaks (failsAnAssertion, lastOutcome)
import Echidna.Errors (ppUnexpectedErrors)
import Echidna.HevmQueue (unsureTests)
import Echidna.LogicalCoverage (mergeLogicalCoverage, formatLogicalCoverageReport)
import Echidna.Pretty (ppTxCall)
import Echidna.SourceMapping (findSrcByMetadata, lookupCodehash)
import Echidna.SymExec.Symbolic (forceWord)
import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Core (CoreKind(..), coreOf, isDeep, kindsIn, nameOf)
import Echidna.Types.Corpus (corpusSize)
import Echidna.Types.Coverage (coverageStatsExact)
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Feedback (FeedbackConf(..), FoundryHooksMode(..))
import Echidna.Types.HevmQueue (HevmQueue(..), ShrinkSummary(..))
import Echidna.Types.SavedState (Beginning(..))
import Echidna.Types.Stored (StoredStats(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), didFail, isOptimizationTest)
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), TxResult)
import Echidna.Types.Worker
import Echidna.Utility (applyAnsiColor, timePrefix)
import Echidna.Worker

ppLogLine :: (MonadReader Env m, MonadIO m) => VM Concrete -> (LocalTime, CampaignEvent) -> m String
ppLogLine vm (time, event@(WorkerEvent workerId FuzzWorker _)) =
  ((timePrefix time <> "[Worker " <> show workerId <> "] ") <>) <$> ppCampaignEventLog vm event
ppLogLine vm (time, event@(WorkerEvent workerId SymbolicWorker _)) =
  ((timePrefix time <> "[Worker " <> show workerId <> ", symbolic] ") <>) <$> ppCampaignEventLog vm event
ppLogLine vm (time, event@(ServerLog _)) =
  ((timePrefix time <> "[Server] ") <>) <$> ppCampaignEventLog vm event
ppLogLine vm (time, event) =
  ((timePrefix time <> " ") <>) <$> ppCampaignEventLog vm event

ppCampaignEventLog :: (MonadReader Env m, MonadIO m) => VM Concrete -> CampaignEvent -> m String
ppCampaignEventLog vm ev = (ppCampaignEvent ev <>) <$> ppTxIfHas where
  ppTxIfHas = case ev of
    (WorkerEvent _ _ (TestFalsified test)) -> ("\n  Call sequence:\n" <>) . unlines <$> mapM (ppTx vm $ length (nub $ (.src) <$> test.reproducer) /= 1) test.reproducer
    _ -> pure ""

ppTraceTree :: MonadReader Env m => VM Concrete -> m String
ppTraceTree vm = do
  dapp     <- asks (.dapp)
  useColor <- asks (.useColor)
  pure . T.unpack $ applyAnsiColor useColor (showTraceTree dapp vm)

ppTotalCalls :: [WorkerState] -> String
ppTotalCalls workerStates = "Total calls: " <> show calls
  where
    calls = sum $ (.ncalls) <$> workerStates

ppSeed :: [WorkerState] -> String
ppSeed [] = "unknown" -- should not happen
ppSeed (campaign:_) = show campaign.genDict.defSeed

ppCampaign :: (MonadIO m, MonadReader Env m) => [WorkerState] -> m String
ppCampaign workerStates = do
  env <- ask
  tests <- liftIO $ traverse readIORef env.testRefs
  testsPrinted <- ppTests tests
  coveragePrinted <- ppCoverage
  let seedPrinted = "Seed: " <> ppSeed workerStates
  corpusPrinted <- ppCorpus
  let callsPrinted = ppTotalCalls workerStates
  kindsPrinted <- (<>) <$> ppKinds workerStates tests <*> liftIO (ppFoundBy env)
  shortenedPrinted <- liftIO $ ppShortened env
  unconfirmedPrinted <- liftIO $ (<>) <$> ppPendingHevm env <*> ppUnconfirmed env
  errorsPrinted <- liftIO $ ppUnexpectedErrors env
  logicalCoveragePrinted <- ppLogicalCoverage workerStates
  pure $ unlines $
    [ testsPrinted
    , coveragePrinted
    , corpusPrinted
    , seedPrinted
    , callsPrinted
    ] ++ shortenedPrinted ++ unconfirmedPrinted ++ errorsPrinted ++ kindsPrinted ++ ppUsedStarts workerStates ++ ppStoredStats workerStates ++ toList (ppFoundryCores env workerStates) ++
    [ logicalCoveragePrinted ]

-- | When the deadline came before all sequences were short: how many were.
ppShortened :: Env -> IO [String]
ppShortened env = do
  recorded <- maybe (pure Nothing) (readIORef . (.shrinkSummary)) env.hevmQueue
  pure [ "Shortening deadline reached: partially shortened (" <> show summary.shortened <> "/" <> show summary.total <> ")"
       | Just summary <- [recorded], summary.timedOut ]

-- | The failures that hevm has not looked at. Their tests still count as open.
ppPendingHevm :: Env -> IO [String]
ppPendingHevm env = do
  n <- length <$> unsureTests env
  pure [ "Unconfirmed evm2 failures waiting for hevm: " <> show n | n > 0 ]

ppUnconfirmed :: Env -> IO [String]
ppUnconfirmed env = do
  n <- countUnconfirmed env
  pure [ "Unconfirmed engine disagreements: " <> show n | n > 0 ]

-- | How often hevm did not confirm what evm2 found, or a call or sequence ended differently
-- when it ran again. Each time counts, as in the totals of 'Echidna.Evm2.noteTotals': one
-- failure that only evm2 sees is found again after every later call of its sequence.
countUnconfirmed :: Env -> IO Int
countUnconfirmed env = case env.evm2 of
  Nothing -> pure 0
  Just evm2 -> do
    notes <- readIORef evm2.notes
    pure $ sum [ n | (note, n) <- Map.toList notes, any (`isPrefixOf` note) disagreements ]
  where
  -- how these notes begin. Behind that they have names of the suite, which can be anything
  disagreements =
    [ "evm2: hevm does not confirm "
    , "evm2: hevm fails, evm2 does not"
    , "evm2: DIFFERENT: "
    , "evm2: sequences checked in hevm, DIFFERENT"
    , "evm2: a run of a foundry worker ends differently" ]

-- | A line for each kind of fuzz worker, when there are several.
ppKinds :: (MonadIO m, MonadReader Env m) => [WorkerState] -> [EchidnaTest] -> m [String]
ppKinds workerStates tests = do
  env <- ask
  let conf = env.cfg.campaignConf
      isFuzzer worker = worker < getNFuzzWorkers conf
      kindOf = coreOf conf.cores
      kinds = kindsIn conf.cores
  forM (if length kinds > 1 then kinds else []) $ \kind -> do
    entries <- liftIO $ corpusSize <$> readIORef (corpusFor env kind)
    let states = [ state | state <- workerStates, isFuzzer state.workerId, kindOf state.workerId == kind ]
        failedFirst = [ () | Just worker <- (.workerId) <$> filter didFail tests, isFuzzer worker, kindOf worker == kind ]
    pure $ nameOf kind <> ": " <> intercalate ", "
      [ "workers " <> show (length states)
      , "calls " <> show (sum $ (.ncalls) <$> states)
      , "sequences " <> show (sum $ (.ncallseqs) <$> states)
      , "corpus entries " <> show entries
      , "tests failed first " <> show (length failedFirst)
      ]

-- | With several kinds of workers: which of them found each failure by themselves, and
-- after how many calls of the worker that was the first of its kind. Where the kinds learn
-- from each other, see 'crossShares', the sums do not say what each would find alone.
ppFoundBy :: Env -> IO [String]
ppFoundBy env = forM env.foundBy readIORef >>= \case
  Just found | length (kindsIn env.cfg.campaignConf.cores) > 1 -> do
    failed <- filter (didFail . snd) <$> traverse (\ref -> (ref,) <$> readIORef ref) env.testRefs
    let conf = env.cfg.campaignConf
        -- a failure that only hevm saw is not in the table
        first test = [ (coreOf conf.cores worker, Nothing) | Just worker <- [test.workerId], worker < getNFuzzWorkers conf ]
        kindsOf (ref, test) = nubBy ((==) `on` fst) $ [ (kind, Just how) | ((kind, ref'), how) <- reverse found, ref' == ref ] <> first test
        line (test, kinds) = "Found by: " <> T.unpack (showTest test) <> ": " <> intercalate ", "
          [ nameOf kind <> maybe " in hevm only" after how | (kind, how) <- kinds ]
        after (calls, stateOf) = " after " <> show calls <> " calls of a worker" <> foldMap (\kind -> ", from a state of " <> nameOf kind) stateOf
        tests = [ (test, kindsOf (ref, test)) | (ref, test) <- failed, not $ isOptimizationTest test ]
        only kind = length [ () | (_, [(kind', _)]) <- tests, kind' == kind ]
        several = length [ () | (_, _ : _ : _) <- tests ]
        kinds = kindsIn conf.cores
        sharing = if crossShares conf.feedback kinds then " (cross-sharing active)" else ""
    pure $ map line tests
      <> [ "Failures found by: " <> intercalate ", " ([ "only " <> nameOf kind <> " " <> show (only kind) | kind <- kinds ] <> ["several " <> show several]) <> sharing ]
  _ -> pure []

-- | Whether these kinds of workers, which are several, learn from each other by the rules of
-- the feedback. Workers of 'isDeep' kinds get sequences of all others. Interactions go to all
-- but the foundry workers, whose calls count for them only as 'foundryHooks' says.
crossShares :: FeedbackConf -> [CoreKind] -> Bool
crossShares feedback kinds = (hasDeep && (feedback.crossShareCoverage || feedback.swarmOnBreak))
  || (feedback.interactionNovelty && (length (filter (/= Foundry) kinds) > 1 || foundryTells))
  where
  hasDeep = any isDeep kinds
  foundryTells = Foundry `elem` kinds && case feedback.foundryHooks of
    FoundryHooksDefault -> hasDeep
    FoundryHooksNever   -> False
    FoundryHooksAlways  -> True

-- | How often each kind began at states that each kind left, when there was a pool of them.
ppUsedStarts :: [WorkerState] -> [String]
ppUsedStarts workerStates = [ "Began at states: " <> intercalate ", " (map line $ Map.toList used) | not (null used) ]
  <> [ nameOf kind <> " began " <> intercalate ", " [ words' <> " " <> show (Map.findWithDefault 0 how times) | (how, words') <- ways ]
     | (kind, times) <- Map.toList began, not (null times) ]
  where
  used = Map.unionsWith add [ Map.mapKeys (state.core,) state.usedStarts | state <- workerStates ]
  add (a, b) (c, d) = (a + c, b + d)
  began = Map.unionsWith (Map.unionWith (+)) [ Map.singleton state.core state.beginnings | state <- workerStates ]
  ways =
    [ (OwnState, "where a sequence of the corpus did"), (BeforeIt, "before that with the calls in between")
    , (Revived, "reviving a state"), (OnTheWay, "on the way to a state"), (AfterSetUp, "after setUp"), (PassedOver, "sequences passed over") ]
  line ((kind, leftBy), (times, new)) = nameOf kind <> " at those of " <> nameOf leftBy <> " " <> show times <> " (" <> show new <> " with new coverage)"

-- | What all workers did with numbers of the storage, if they counted it.
ppStoredStats :: [WorkerState] -> [String]
ppStoredStats workerStates = case foldMap (.storedStats) workerStates of
  Nothing -> []
  Just stats ->
    [ "Stored numbers written: new " <> show stats.writesNew <> ", overwritten " <> show stats.writesUpdate
        <> ", cleared " <> show stats.writesClear <> ", calls after the last extremum that counts " <> show stats.extremaBudgetHits
    , "Stored numbers drawn: overwritten " <> show stats.drawsUpdated <> ", new " <> show stats.drawsFresh
        <> ", used " <> show stats.drawsInjected <> ", no room " <> show stats.drawsMissedFit
        <> ", with a full pool " <> show stats.drawsFull <> ", new calls with an empty pool " <> show stats.drawsEmpty
    ]

ppLogicalCoverage :: (MonadIO m, MonadReader Env m) => [WorkerState] -> m String
ppLogicalCoverage workerStates = do
  conf <- asks (.cfg.campaignConf)
  if not conf.logicalCoverage then
    pure ""
  else do
    let merged = mergeLogicalCoverage conf.logicalCoverageMaxReasons (map (.logicalCoverage) workerStates)
    pure $ unlines (formatLogicalCoverageReport conf.logicalCoverageTopN merged)

-- | Given rules for pretty-printing associated addresses, and whether to print
-- them, pretty-print a 'Transaction'.
ppTx :: (MonadReader Env m, MonadIO m) => VM Concrete -> Bool -> Tx -> m String
ppTx _ _ Tx { call = NoCall, delay } =
  pure $ "*wait*" <> ppDelay delay
ppTx vm printName tx = do
  contractName <- case tx.call of
    SolCall _ -> Just <$> contractNameForAddr vm tx.dst
    _ -> pure Nothing
  names <- asks (.cfg.namesConf)
  tGas  <- asks (.cfg.txConf.txGas)
  pure $
    unpack (maybe "" (<> ".") contractName) <> ppTxCall vm.labels tx.call
    <> (if not printName then "" else prettyName names Sender tx.src <> prettyName names Receiver tx.dst)
    <> (if tx.gas == tGas then "" else " Gas: " <> show tx.gas)
    <> (if tx.gasprice == 0 then "" else " Gas price: " <> show tx.gasprice)
    <> (if tx.value == 0 then "" else " Value: " <> show tx.value)
    <> ppDelay tx.delay
  where
    prettyName names t addr = case names t addr of
      "" -> ""
      s -> s <> label addr
    label addr = case Map.lookup addr vm.labels of
      Nothing -> ""
      Just l -> " «" <> T.unpack l <> "»"

contractNameForAddr :: (MonadReader Env m, MonadIO m) => VM Concrete -> Addr -> m Text
contractNameForAddr vm addr = do
  case Map.lookup (LitAddr addr) (vm ^. #env % #contracts) of
    Just contract -> do
      -- Figure out contract compile-time codehash
      codehashMap <- asks (.codehashMap)
      dapp <- asks (.dapp)
      let codehash = forceWord contract.codehash
      compileTimeCodehash <- liftIO $ lookupCodehash codehashMap codehash contract dapp
      -- See if we know the name
      cache <- asks (.contractNameCache)
      nameMap <- liftIO $ readIORef cache
      case Map.lookup compileTimeCodehash nameMap of
        Just name -> pure name
        Nothing -> do
          -- Cache miss, compute and store the name
          let maybeName = case findSrcByMetadata contract dapp of
                Just solcContract -> Just $ contractNamePart solcContract.contractName
                Nothing -> Nothing
              finalName = fromMaybe (T.pack $ show addr) maybeName
          -- Store in cache using compile-time codehash as key
          liftIO $ atomicModifyIORef' cache $ \m -> (Map.insert compileTimeCodehash finalName m, ())
          pure finalName
    Nothing -> pure $ T.pack $ show addr

ppDelay :: (W256, W256) -> [Char]
ppDelay (time, block) =
  (if time == 0 then "" else " Time delay: " <> show (toInteger time) <> " seconds")
  <> (if block == 0 then "" else " Block delay: " <> show (toInteger block))

-- | Pretty-print the coverage a 'Campaign' has obtained.
ppCoverage :: (MonadIO m, MonadReader Env m) => m String
ppCoverage = do
  env <- ask
  (points, uniqueCodehashes) <- liftIO $ coverageStatsExact env.coverageRefInit env.coverageRefRuntime
  edges <- liftIO $ atomicReadInt env.coverageEdgePoints
  pure $ "Unique instructions: " <> show points <> "\n" <>
         "Unique codehashes: " <> show uniqueCodehashes <>
         (if edges > 0 then "\nUnique edges: " <> show edges else "")

-- | Pretty-print the corpus a 'Campaign' has obtained.
ppCorpus :: (MonadIO m, MonadReader Env m) => m String
ppCorpus = do
  sizes <- liftIO . ppCorpusSizes =<< ask
  pure $ "Corpus size: " <> sizes

-- | How many sequences the corpus has, with several kinds of workers that of each.
ppCorpusSizes :: Env -> IO String
ppCorpusSizes env = case kindsIn env.cfg.campaignConf.cores of
  [kind] -> show <$> size kind
  kinds -> intercalate " + " <$> traverse (\kind -> (<> " " <> nameOf kind) . show <$> size kind) kinds
  where size = fmap corpusSize . readIORef . corpusFor env

-- | How often the workers had to wait for an RPC, if they had to.
ppRpcWaits :: Env -> IO String
ppRpcWaits env = readIORef env.rpcWaits <&> \n ->
  if n == 0 then "" else ", waits because no RPC answered: " <> show n

-- | How often workers were started again after a crash, if they were. It stands before
-- 'ppTroubles': all behind the dead workers is taken for a part of them.
ppRestarts :: Int -> String
ppRestarts restarts = if restarts == 0 then "" else ", restarts: " <> show restarts

-- | The workers that ended with an error, and the calls that hevm could not run.
-- It stands at the end of the status line, where @--cluster-status@ reads it.
ppTroubles :: Env -> [WorkerState] -> IO String
ppTroubles env workerStates = do
  stopped <- readIORef env.hevmStopped
  let dead = [ show worker.workerId <> " (" <> why <> ")" | worker <- workerStates, Just why <- [worker.diedOf] ]
  pure $ (if stopped == 0 then "" else ", calls hevm cannot run: " <> show stopped)
    <> (if null dead then "" else ", DEAD WORKERS: " <> intercalate ", " dead)

-- | What the cores of the foundry workers say, all together, if there are any.
-- Their corpus is the one they fuzz with, not the files.
ppFoundryCores :: Env -> [WorkerState] -> Maybe String
ppFoundryCores env workerStates
  | workers == 0 = Nothing
  | otherwise = Just $ "foundry cores: " <> show (length cores) <> "/" <> show workers <> " work"
      <> ", runs " <> total (.runs) <> " (" <> total (.laterStarts) <> " from " <> total (.usedStates) <> " saved states), calls " <> total (.calls)
      <> ", sequences " <> total (.sequences) <> " (" <> total (.favored) <> " favored), jumps " <> most (.jumps)
      <> ", dictionary " <> most (.inDictionary) <> " + " <> most (.addresses) <> " addresses"
      <> ", passed on " <> total (.passedOn) <> ", received " <> total (.received)
      <> (if any ((> 0) . (.filesLeft)) cores then ", start files " <> most (\core -> core.files - core.filesLeft) <> " of " <> most (.files) else "")
  where
    conf = env.cfg.campaignConf
    workers = length $ filter ((== Foundry) . coreOf conf.cores) [0 .. getNFuzzWorkers conf - 1]
    cores = mapMaybe (.coreNumbers) $ filter (isNothing . (.diedOf)) workerStates
    total field = show $ sum $ field <$> cores
    -- each has its own, with much the same in it
    most field = show $ maximum $ 0 : (field <$> cores)

-- | Pretty-print the status of a solved test.
ppFail :: (MonadReader Env m, MonadIO m) => Maybe (Int, Int) -> TxResult -> VM Concrete -> [Tx] -> m String
ppFail _ result _ []  =
  pure $ "failed!💥  \n  Reason: " <> show result <> "\n  No transactions were needed to reach the failure."
ppFail b result vm xs = do
  let status = case b of
        Nothing    -> ""
        Just (n,m) -> ", shrinking " <> progress n m
  prettyTxs <- mapM (ppTx vm $ length (nub $ (.src) <$> xs) /= 1) xs
  traces <- ppTraceTree vm
  pure $ "failed!💥  \n  Reason: " <> show result <> "\n  Call sequence" <> status <> ":\n"
         <> unlines (("    " <>) <$> prettyTxs) <> "\n"
         <> "Traces: \n" <> traces

-- | Pretty-print the status of a solved test.
ppFailWithTraces :: (MonadReader Env m, MonadIO m) => Maybe (Int, Int) -> TxResult -> VM Concrete -> [(Tx, VM Concrete)] -> m String
ppFailWithTraces  _ result _ []  =
  pure $ "failed!💥  \n  Reason: " <> show result <> "\n  No transactions were needed to reach the failure."
ppFailWithTraces b result finalVM results = do
  let xs = fst <$> results
  let status = case b of
        Nothing    -> ""
        Just (n,m) -> ", shrinking " <> progress n m
  let printName = length (nub $ (.src) <$> xs) /= 1
  prettyTxs <- forM results $ \(tx, vm) -> do
    txPrinted <- ppTx vm printName tx
    traces <- ppTraceTree vm
    pure $ txPrinted <> "\nTraces:\n" <> traces
  finalTraces <- ppTraceTree finalVM
  pure $ "failed!💥  \n  Reason: " <> show result <> "\n  Call sequence" <> status <> ":\n"
         <> unlines (("    " <>) <$> prettyTxs) <> "\n"
         <> "Test traces: \n" <> finalTraces

-- | Pretty-print the status of a test.

ppTS :: (MonadReader Env m, MonadIO m) => TestState -> TxResult -> VM Concrete -> [Tx] -> m String
ppTS (Failed e) _ _ _  = pure $ "could not evaluate ☣\n  " <> show e
ppTS Solved     res vm l = ppFail Nothing res vm l
ppTS Passed     _ _ _  = pure " passed! 🎉"
ppTS Open      _ _ []  = pure "passing"
ppTS Unsolvable _ _ _ = pure "verified ✅"
ppTS Open      res vm r  = ppFail Nothing res vm r
ppTS (Large n) res vm l  = do
  m <- asks (.cfg.campaignConf.shrinkLimit)
  ppFail (if n < m then Just (n, m) else Nothing) res vm l

ppOPT :: (MonadReader Env m, MonadIO m) => TestState -> VM Concrete -> [Tx] -> m String
ppOPT (Failed e) _ _  = pure $ "could not evaluate ☣\n  " <> show e
ppOPT Solved     vm l = ppOptimized Nothing vm l
ppOPT Passed     _ _  = pure " passed! 🎉"
ppOPT Unsolvable _ _ = error "unreachable: optimization tests should not be unsolvable"
ppOPT Open      vm r  = ppOptimized Nothing vm r
ppOPT (Large n) vm l  = do
  m <- asks (.cfg.campaignConf.shrinkLimit)
  ppOptimized (if n < m then Just (n, m) else Nothing) vm l

-- | Pretty-print the status of an optimized test.
ppOptimized :: (MonadReader Env m, MonadIO m) => Maybe (Int, Int) -> VM Concrete -> [Tx] -> m String
ppOptimized _ _ []  = pure "Call sequence:\n(no transactions)"
ppOptimized b vm xs = do
  let status = case b of
        Nothing    -> ""
        Just (n,m) -> ", shrinking " <> progress n m
  prettyTxs <- mapM (ppTx vm $ length (nub $ (.src) <$> xs) /= 1) xs
  traces <- ppTraceTree vm
  pure $ "\n  Call sequence" <> status <> ":\n"
         <> unlines (("    " <>) <$> prettyTxs) <> "\n"
         <> "Traces: \n" <> traces

-- | Pretty-print the status of all 'SolTest's in a 'Campaign'.
ppTests :: (MonadReader Env m, MonadIO m) => [EchidnaTest] -> m String
ppTests tests = do
  unlines . catMaybes <$> mapM pp tests
  where
  pp t =
    case t.testType of
      PropertyTest n _ -> do
        status <- ppTS t.state t.result (fromJust t.vm) t.reproducer
        pure $ Just (T.unpack n <> ": " <> status)
      CallTest n _ -> do
        status <- ppTS t.state t.result (fromJust t.vm) t.reproducer
        pure $ Just (T.unpack n <> ": " <> status)
      AssertionTest _ s _ -> do
        let vm = fromJust t.vm
        status <- ppTS t.state t.result vm t.reproducer
        env <- ask
        asserted <- if didFail t then liftIO $ runReaderT (failsAnAssertion t vm) env else pure True
        pure $ Just (T.unpack (encodeSig s) <> ": " <> status
          <> if asserted then "" else "\n  No assertion failed, the invariant reverted: " <> T.unpack (lastOutcome vm) <> "\n")
      OptimizationTest n _ -> do
        status <- ppOPT t.state (fromJust t.vm) t.reproducer
        pure $ Just (T.unpack n <> ": max value: " <> show t.value <> "\n" <> status)
      Exploration -> pure Nothing

ppTestName :: EchidnaTest -> String
ppTestName t =
  case t.testType of
    PropertyTest n _ -> T.unpack n
    CallTest n _ -> T.unpack n
    AssertionTest _ s _ -> T.unpack (encodeSig s)
    OptimizationTest n _ -> T.unpack n <> ": max value: " <> show t.value
    Exploration -> "<exploration>"

-- | Given a number of boxes checked and a number of total boxes, pretty-print
-- progress in box-checking.
progress :: Int -> Int -> String
progress n m = show n <> "/" <> show m
