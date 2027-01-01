module Common
  ( testConfig
  , runContract
  , runContractOn
  , testContract
  , testContractV
  , solcV
  , withSolcVersion
  , testContract'
  , testContractNamed
  , checkConstructorConditions
  , optimized
  , solnFor
  , solved
  , passed
  , verified
  , solvedLen
  , solvedWith
  , solvedWithout
  , solvedUsing
  , countCorpus
  , codeUnits
  , uniqueCodehashes
  , hitCountInvariants
  , lineExecutionsReported
  , uniqueEdgesAtLeast
  , overrideQuiet
  , loadSolTests
  , emptyEnv
  , checkCoverageUsesCorpusDir
  , gasConsumedGt
  ) where

import Control.Concurrent.STM (newBroadcastTChanIO)
import Control.Monad (forM, forM_)
import Control.Monad.Random (getRandomR)
import Control.Monad.Reader (runReaderT)
import Data.DoubleWord (Int256)
import Data.Function ((&))
import Data.IORef
import Data.Primitive.PrimArray (readPrimArray)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Vector.Unboxed qualified as VU
import Data.List.NonEmpty (NonEmpty(..))
import Data.List.Split (splitOn)
import Data.Map qualified as Map
import Data.List (isSuffixOf)
import Data.Maybe (fromMaybe, isJust)
import Data.Word (Word64)
import Data.SemVer (Version, version, fromText)
import Data.Text (Text, pack)
import Data.Text qualified as T
import System.Process (readProcess)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (testCase, assertBool)

import EVM.Dapp (DappInfo(..))
import EVM.Solidity (Contracts(..), BuildOutput(..), SolcContract(..))
import EVM.Types hiding (Env, Gas)

import Echidna (mkEnv, prepareContract)
import Echidna.Agent.Fuzzer (FuzzerAgent(..))
import Echidna.Agent.Symbolic (SymbolicAgent(..))
import Echidna.Config (parseConfig, defaultConfig)
import Echidna.Solidity (selectMainContract, mkTests, loadSpecified, compileContracts)
import Echidna.Test (checkETest)
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign
import Echidna.Types.Config (Env(..), EConfig(..), EConfigWithUsage(..))
import Echidna.Coverage.HitCounts (HitCountSnapshot(..), snapshotHitCounts)
import Echidna.Output.Source (CoverageSnapshot(..), LineExecutions(..), coverageLineExecutions, coverageLineHits, ppCoveredCode, snapshotCoverage)
import Echidna.Types.Corpus (corpusSize)
import Echidna.Types.Coverage (CovEntry(..), CoverageFileType(..), coverageStatsExact)
import Echidna.Types.Signature (ContractName)
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.Worker (WorkerType(..))
import Echidna.Types.World (MedusaFunctions(..), World(..))

testConfig :: EConfig
testConfig = defaultConfig & overrideQuiet
                           & overrideLimits

overrideQuiet :: EConfig -> EConfig
overrideQuiet conf =
  conf { solConf = conf.solConf { quiet = True }}

overrideLimits :: EConfig -> EConfig
overrideLimits conf =
  conf { campaignConf = conf.campaignConf { testLimit = 10000
                                          , shrinkLimit = 4000 }}

type SolcVersion = Version
type SolcVersionComp = Version -> Bool

solcV :: (Int, Int, Int) -> SolcVersion
solcV (x,y,z) = version x y z [] []

withSolcVersion :: Maybe SolcVersionComp -> IO () -> IO ()
withSolcVersion Nothing t = t
withSolcVersion (Just f) t = do
  sv <- readProcess "solc" ["--version"] ""
  let sv' = case splitOn "Version: " sv of
              _:x:_ -> x
              _ -> error "unexpected output"
  let sv'' = case splitOn "+" sv' of
               x:_ -> x
               _ -> error "unexpected output"
  case fromText $ pack sv'' of
    Right v' -> if f v' then t else assertBool "skip" True
    Left e   -> error $ show e

runContract :: FilePath -> Maybe ContractName -> EConfig -> WorkerType -> IO (Env, WorkerState)
runContract = runContractOn []

-- | Like 'runContract', and the worker first replays these sequences.
runContractOn :: [(FilePath, [Tx])] -> FilePath -> Maybe ContractName -> EConfig -> WorkerType -> IO (Env, WorkerState)
runContractOn corpus f selectedContract cfg workerType = do
  seed <- maybe (getRandomR (0, maxBound)) pure cfg.campaignConf.seed
  buildOutput <- compileContracts cfg.solConf (f :| [])

  (vm, env, dict) <- prepareContract cfg (f :| []) buildOutput selectedContract seed

  bus <- newBroadcastTChanIO
  stateRef <- newIORef (error "WorkerState not initialized")
  case workerType of
    FuzzWorker -> do
       let agent = FuzzerAgent 
             { fuzzerId = 0
             , covSlot = 0
             , initialVm = vm
             , initialDict = dict
               , initialCorpus = fmap (pure . Just) <$> corpus
               , testLimit = cfg.campaignConf.testLimit
               , stateRef = stateRef
               , emitStopEvent = True
               }
       runAgent agent bus env
    SymbolicWorker -> do
       let agent = SymbolicAgent
             { covSlot = 0
             , initialVm = vm
             , initialDict = dict
             , initialCorpus = []
             , contractName = selectedContract
             , stateRef = stateRef
             }
       runAgent agent bus env

  finalState <- readIORef stateRef

  -- TODO: consider snapshotting the state so checking functions don't need to
  -- be IO
  pure (env, finalState)

testContract
  :: FilePath
  -> Maybe FilePath
  -> [(String, (Env, WorkerState) -> IO Bool)]
  -> TestTree
testContract fp cfg = testContract' fp Nothing Nothing cfg True FuzzWorker

testContractV
  :: FilePath
  -> Maybe SolcVersionComp
  -> Maybe FilePath
  -> [(String, (Env, WorkerState) -> IO Bool)]
  -> TestTree
testContractV fp v cfg = testContract' fp Nothing v cfg True FuzzWorker

testContract'
  :: FilePath
  -> Maybe ContractName
  -> Maybe SolcVersionComp
  -> Maybe FilePath
  -> Bool
  -> WorkerType
  -> [(String, (Env, WorkerState) -> IO Bool)]
  -> TestTree
testContract' fp = testContractNamed fp fp

testContractNamed
  :: String
  -> FilePath
  -> Maybe ContractName
  -> Maybe SolcVersionComp
  -> Maybe FilePath
  -> Bool
  -> WorkerType
  -> [(String, (Env, WorkerState) -> IO Bool)]
  -> TestTree
testContractNamed name fp n v configPath s workerType expectations = testCase name $ withSolcVersion v $ do
  c <- case configPath of
    Just path -> do
      parsed <- parseConfig path
      pure parsed.econfig
    Nothing -> pure testConfig
  let c' = c & overrideQuiet
             & (if s then overrideLimits else id)
  result <- runContract fp n c' workerType
  forM_ expectations $ \(message, assertion) -> do
    assertion result >>= assertBool message

-- | Given a file and an optional contract name, compile the file as solidity, then, if a name is
-- given, try to find the specified contract (assuming it is in the file provided), otherwise, find
-- the first contract in the file. Take said contract and return an initial VM state with it loaded,
-- its ABI (as 'SolSignature's), and the names of its Echidna tests. NOTE: unlike 'loadSpecified',
-- contract names passed here don't need the file they occur in specified.
loadSolTests
  :: EConfig
  -> BuildOutput
  -> Maybe Text
  -> IO (VM Concrete, Env, [EchidnaTest])
loadSolTests cfg buildOutput name = do
  let solConf = cfg.solConf
      (Contracts contractMap) = buildOutput.contracts
      contracts = Map.elems contractMap
      eventMap = Map.unions $ map (.eventMap) contracts
      world = World solConf.sender mempty Nothing [] mempty (MedusaFunctions mempty mempty mempty mempty mempty) [] eventMap mempty
  mainContract <- selectMainContract solConf name contracts
  echidnaTests <- mkTests solConf cfg.campaignConf mainContract
  env <- mkEnv cfg buildOutput echidnaTests world Nothing
  vm <- loadSpecified env mainContract contracts
  pure (vm, env, echidnaTests)

-- | An 'Env' without contracts and tests, which needs no compiler.
emptyEnv :: EConfig -> IO Env
emptyEnv cfg = mkEnv cfg mempty [] world Nothing
  where world = World mempty mempty Nothing [] mempty (MedusaFunctions mempty mempty mempty mempty mempty) [] mempty mempty

checkConstructorConditions :: FilePath -> String -> TestTree
checkConstructorConditions fp as = testCase fp $ do
  let cfg = testConfig
  buildOutput <- compileContracts cfg.solConf (pure fp)
  (v, env, t) <- loadSolTests cfg buildOutput Nothing
  r <- flip runReaderT env $ mapM (`checkETest` v) t
  mapM_ (\(x,_) -> assertBool as (forceBool x)) r
  where forceBool (BoolValue b) = b
        forceBool _ = error "BoolValue expected"

getResult :: Text -> [EchidnaTest] -> Maybe EchidnaTest
getResult n tests =
  case filter findTest tests of
    []  -> Nothing
    [x] -> Just x
    _   -> error "found more than one tests"

  where findTest test = case test.testType  of
                          PropertyTest t _        -> t == n
                          AssertionTest _ (t,_) _ -> t == n
                          CallTest t _            -> t == n
                          OptimizationTest t _    -> t == n
                          _                       -> False

optnFor :: Text -> (Env, WorkerState) -> IO (Maybe TestValue)
optnFor n (env, _) = do
  tests <- traverse readIORef env.testRefs
  pure $ case getResult n tests of
    Just t -> Just t.value
    _      -> Nothing

optimized :: Text -> Int256 -> (Env, WorkerState) -> IO Bool
optimized n v final = do
  x <- optnFor n final
  pure $ case x of
    Just (IntValue o1) -> o1 >= v
    Nothing            -> error "nothing"
    _                  -> error "incompatible values"

solnFor :: Text -> (Env, WorkerState) -> IO (Maybe [Tx])
solnFor n (env, _) = do
  tests <- traverse readIORef env.testRefs
  pure $ case getResult n tests of
    Just t -> if null t.reproducer then Nothing else Just t.reproducer
    _      -> Nothing

solved :: Text -> (Env, WorkerState) -> IO Bool
solved t f = isJust <$> solnFor t f

passed :: Text -> (Env, WorkerState) -> IO Bool
passed n (env, _) = do
  tests <- traverse readIORef env.testRefs
  pure $ case getResult n tests of
    Just t | isPassed t -> True
    Just t | isOpen t   -> True
    Nothing             -> error ("no test was found with name: " ++ show n)
    _                   -> False

verified :: Text -> (Env, WorkerState) -> IO Bool
verified n (env, _) = do
  tests <- traverse readIORef env.testRefs
  pure $ case getResult n tests of
    Just t | isVerified t -> True
    Just t | isOpen t     -> True
    Nothing               -> error ("no test was found with name: " ++ show n)
    _                     -> False

solvedLen :: Int -> Text -> (Env, WorkerState) -> IO Bool
solvedLen i t final = (== Just i) . fmap length <$> solnFor t final

solvedUsing :: Text -> Text -> (Env, WorkerState) -> IO Bool
solvedUsing f t final =
  maybe False (any $ matchCall . (.call)) <$> solnFor t final
  where matchCall (SolCall (f',_)) = f' == f
        matchCall _                = False

-- NOTE: this just verifies a call was found in the solution. Doesn't care about ordering/seq length
solvedWith :: TxCall -> Text -> (Env, WorkerState) -> IO Bool
solvedWith tx t final =
  maybe False (any $ (== tx) . (.call)) <$> solnFor t final

solvedWithout :: TxCall -> Text -> (Env, WorkerState) -> IO Bool
solvedWithout tx t final =
  maybe False (all $ (/= tx) . (.call)) <$> solnFor t final

-- | Check the number of creation and runtime code units with coverage.
codeUnits :: Int -> Int -> (Env, WorkerState) -> IO Bool
codeUnits nCreation nRuntime (env, _) = do
  creation <- readIORef env.coverageRefInit
  runtime <- readIORef env.coverageRefRuntime
  pure $ Map.size creation == nCreation && Map.size runtime == nRuntime

-- | Check the number of distinct contracts with coverage, as reported.
uniqueCodehashes :: Int -> (Env, WorkerState) -> IO Bool
uniqueCodehashes n (env, _) = do
  (_, codehashes) <- coverageStatsExact env.coverageRefInit env.coverageRefRuntime
  pure $ codehashes == n

-- | Hit counts agree with coverage: a pc has executions iff it is covered,
-- failed executions never exceed executions, no unit was dropped, and at
-- least one covered pc executed only inside failing transactions.
hitCountInvariants :: (Env, WorkerState) -> IO Bool
hitCountInvariants (env, _) = do
  creation <- readIORef env.coverageRefInit
  runtime <- readIORef env.coverageRefRuntime
  snaps <- snapshotHitCounts env.coverageSlots
  let units = Map.elems creation ++ Map.elems runtime
  checks <- forM units $ \entry -> case Map.lookup (entry.kind, entry.key) snaps of
    Nothing -> pure (False, False)
    Just snap -> do
      depths <- forM [0 .. entry.len - 1] $ \pc -> readPrimArray entry.bits (2 * pc)
      let execs = VU.toList snap.execs
          failed = VU.toList snap.failedExecs
          agree = and [ (e > 0) == (d /= 0) | (e, d) <- zip execs depths ]
          bounded = and (zipWith (<=) failed execs)
          onlyFailing = or [ f == e && e > 0 | (e, f) <- zip execs failed ]
      pure (agree && bounded && not snap.incomplete, onlyFailing)
  pure $ not (null checks) && all fst checks && any snd checks

-- | On coverage/hitcounts.sol the executions feed (@coverage_exec_counts.json@,
-- MCP @get_coverage_executions@) counts executions: the loop body runs more
-- often than its function header, the always-reverting line runs only inside
-- failed transactions, and both feeds cover the same lines. The line-hits
-- feed Sentry reads keeps LCOV's @DA:@ values.
lineExecutionsReported :: (Env, WorkerState) -> IO Bool
lineExecutionsReported (env, _) = do
  snapshot <- snapshotCoverage env
  let contracts = Map.elems env.dapp.solcByName
      hits = snapshot.hits
      executions = coverageLineExecutions env.sourceCache env.runnableLines snapshot.units hits contracts []
      lineHits = coverageLineHits env.sourceCache env.runnableLines snapshot.merged contracts []
      lcov = ppCoveredCode Lcov env.sourceCache env.runnableLines contracts snapshot Nothing "" []
      lcovDA = Map.fromList
        [ (read (T.unpack l) :: Int, read (T.unpack c) :: Word64)
        | da <- T.lines lcov, Just rest <- [T.stripPrefix "DA:" da]
        , [l, c] <- [T.splitOn "," rest] ]
      onFixture :: Map.Map FilePath (Map.Map Int a) -> [Map.Map Int a]
      onFixture m = [ lines' | (path, lines') <- Map.toList m, "hitcounts.sol" `isSuffixOf` path ]
  case (onFixture executions, onFixture lineHits) of
    ([file], [hitsFile]) -> do
      let at n = Map.lookup n file
          execsAt n = maybe 0 (fromMaybe 0 . (.executions)) (at n)
          header = execsAt 6      -- function loop(uint8 n) public {
          body = execsAt 8        -- total += i;
          reverting = at 13       -- total += x; (always followed by a revert)
          revertsOnly = case reverting of
            Just (LineExecutions (Just e) (Just f)) -> e > 0 && e == f
            _ -> False
          sameLines = Map.keys file == Map.keys hitsFile
          hitsMatchLcov = and [ Map.lookup n lcovDA == Just v | (n, v) <- Map.toList hitsFile ]
      pure $ isJust hits && header > 0 && body > header && revertsOnly && sameLines && hitsMatchLcov
    _ -> pure False

-- | At least @n@ distinct jump edges were recorded (edge coverage on).
uniqueEdgesAtLeast :: Int -> (Env, WorkerState) -> IO Bool
uniqueEdgesAtLeast n (env, _) = (>= n) <$> readPrimVar env.coverageEdgePoints

countCorpus :: Int -> (Env, WorkerState) -> IO Bool
countCorpus n (env, _) = do
  corpus <- readIORef env.corpusRef
  pure $ corpusSize corpus == n

-- | Check that gas consumed is greater than a specified threshold.
-- Useful for verifying gas accounting works correctly
gasConsumedGt :: Int -> (Env, WorkerState) -> IO Bool
gasConsumedGt minGas (_, workerState) = pure $ workerState.totalGas > minGas

-- | Check that coverage falls back to corpus directory when coverageDir is not set.
checkCoverageUsesCorpusDir :: FilePath -> (Env, WorkerState) -> IO Bool
checkCoverageUsesCorpusDir expectedCorpusDir (env, _) = do
  -- verify configuration: corpusDir set, coverageDir not set
  case (env.cfg.campaignConf.corpusDir, env.cfg.campaignConf.coverageDir) of
    (Just corpusDir, Nothing) -> pure $ corpusDir == expectedCorpusDir
    _ -> pure False
