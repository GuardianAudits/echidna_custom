-- | Workers of different kinds in one campaign, see "Echidna.Types.Core".
module Tests.Cores (coreTests, Campaign, prepare, prepareFor, prepareWith, fuzzAs) where

import Control.Concurrent (forkFinally, isEmptyMVar, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.STM (TChan, atomically, dupTChan, newBroadcastTChanIO, tryReadTChan)
import Control.Exception (throwIO)
import Control.Monad (forM, forM_, void, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Random.Strict (evalRandT, mkStdGen)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (runStateT)
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Y
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import EVM.ABI (AbiType(..), AbiValue(..))
import EVM.Types (VM, VMType(Concrete), W256, keccak')

import Common (overrideQuiet, runContract, solcV, withSolcVersion)
import Echidna (prepareContract)
import Echidna.ABI (GenDict(..))
import Echidna.Agent.Fuzzer (FuzzerAgent(..))
import Echidna.Config (checkCores, defaultConfig)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Execution (updateTests)
import Echidna.LogicalCoverage (CallStats(..), LogicalCoverage(..), logicalCoverageByCore)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..), corpusFor)
import Echidna.Types.Core (CoreKind(..), DictionaryLimits(..), HowMany(..), Rules(..), coreOf, rulesOf, splitAmong, switches, switchesOff)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.SavedState (SavedState(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), didFail)
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerType(..))
import Echidna.UI.Report (ppCampaign)

coreTests :: TestTree
coreTests = testGroup "Kinds of workers"
  [ testCase "without a cores line the calls of a seed stay the same" $
      withSolcVersion (Just (>= solcV (0,8,25))) $ do
        let recorded = 0x8d2245ef22006774bbcb4ba6dde47dd85d845827e44f0cdba961c0e9b15cbb9a
        fingerprint Hevm >>= assertEqual "hevm" recorded
        when Evm2.available $ fingerprint FastEvm >>= assertEqual "evm2" recorded
  , testCase "cores and switchesOff in a config file" $ do
      map (coreOf defaultConfig.campaignConf.cores) [0 .. 3] @?= [Echidna, Echidna, Echidna, Echidna]
      both <- right "cores: [echidna, medusish]"
      map (coreOf both.campaignConf.cores) [0 .. 3] @?= [Echidna, Medusish, Echidna, Medusish]
      map (coreOf [Echidna, Echidna, Foundry]) [0 .. 5] @?= [Echidna, Echidna, Foundry, Echidna, Echidna, Foundry]
      both.campaignConf.medusishRules @?= rulesOf Medusish
      less <- right "cores: [medusish]\nswitchesOff: [arithmetic, freshShare]"
      less.campaignConf.medusishRules @?= (rulesOf Medusish) { arithmetic = False, freshShare = 0 }
      -- with everything off nothing is left of the other kind
      switchesOff (fst <$> switches) (rulesOf Medusish) @?= Right (rulesOf Echidna)
      deep <- right "cores: [echidna, echidna-deep, foundry]"
      deep.campaignConf.cores @?= [Echidna, EchidnaDeep, Foundry]
      wrong "cores: [medusa]" "unknown kind of worker"
      wrong "switchesOff: [arithmetics]" "unknown rule"
  , testCase "how many foundry workers use saved states" $ do
      forM_ [("", ShareOfWorkers 1), ("true", ShareOfWorkers 1), ("false", SoManyWorkers 0), ("3", SoManyWorkers 3), ("0.5", ShareOfWorkers 0.5), ("1", SoManyWorkers 1)] $ \(yaml, wanted) ->
        right ("foundrySavedStates: " <> yaml) >>= \conf -> conf.campaignConf.foundrySavedStates @?= wanted
      wrong "foundrySavedStates: -1" "a number of workers"
      wrong "foundrySavedStates: 1.5" "foundrySavedStates"
  , testCase "how much the dictionary of foundry workers holds" $ do
      let limits yaml = (.campaignConf.foundryDictionary) <$> right yaml
      limits "" >>= (@?= DictionaryLimits Nothing Nothing Nothing)
      limits "foundryMaxFuzzDictionaryValues: 50\nfoundryMaxFuzzDictionaryAddresses: max\nfoundryMaxFuzzDictionaryLiterals: 7"
        >>= (@?= DictionaryLimits (Just 50) (Just maxBound) (Just 7))
      forM_ ["0", "-1", "1.5", "many", "true", "[5]"] $ \value -> do
        wrong ("foundryMaxFuzzDictionaryValues: " <> value) "foundryMaxFuzzDictionaryValues: a number from 1, or max"
        wrong ("foundryMaxFuzzDictionaryLiterals: " <> value) "foundryMaxFuzzDictionaryLiterals: a number from 1, or max"
  , testCase "what other kinds of workers cannot have is refused" $ do
      let refused yaml = either id (const "nothing") . checkCores <$> right yaml
      refused "cores: [echidna, medusish]" >>= (@?= "medusish workers are not finished yet")
      refused "cores: [foundry]\nengine: hevm" >>= (@?= "foundry workers need engine: evm2")
      refused "cores: [echidna]\nengine: hevm" >>= (@?= "nothing")
      when Evm2.available $ do
        let foundry more = refused $ "cores: [echidna, foundry]\nengine: evm2" <> more
        foundry "" >>= (@?= "nothing")
        refused "cores: [echidna-deep]\nengine: evm2\ncoverage: false" >>= (@?= "echidna-deep workers need coverage: true")
        foundry "\ncoverage: false" >>= (@?= "foundry workers need coverage: true")
        foundry "\nallEvents: true" >>= (@?= "foundry workers need allEvents: false, with it every call runs in hevm")
        foundry "\nworkers: 2\ncluster:\n  isolated: true" >>= (@?= "nothing")
        refused "cores: [foundry, echidna]\nengine: evm2\nworkers: 1\ncluster:\n  isolated: true"
          >>= (@?= "a shard with foundry workers needs an echidna worker too, to replay what other shards found")
  , testCase "sourceNumbers: the dictionary has the numbers of the sources" $ do
      let dictionary cores sourceNumbers = do
            (_, _, dict) <- prepare "cores/Numbers.sol" "Numbers" Hevm $ \conf -> conf { cores, sourceNumbers }
            pure dict.constants
          numbers size dict = Set.map (\case { AbiUInt _ n -> toInteger n; _ -> 0 }) $ Map.findWithDefault mempty (AbiUIntType size) dict
          near = Set.fromList [9997 .. 10003]
      without <- dictionary [] Nothing
      near `Set.intersection` numbers 256 without @?= mempty
      with <- dictionary [Echidna, Medusish] Nothing
      near Set.\\ (numbers 256 with `Set.intersection` numbers 16 with) @?= mempty
      -- a sum of two numbers is known, with the name of a constant it is not
      [ n | n <- [10 ^ (18 :: Int), 10 ^ (24 :: Int), 86407, 2 ^ (64 :: Int) - 1, 20000], n `Set.notMember` numbers 256 with ] @?= [20000]
      Map.lookup AbiStringType with @?= Just (Set.fromList [AbiString "a word"])
      dictionary [Echidna, Medusish] (Just False) >>= (@?= without)
      dictionary [Echidna, Echidna] Nothing >>= (@?= without)
      dictionary [] (Just True) >>= (@?= with)
  , testCase "every kind replays all sequences" $ do
      splitAmong (replicate 3 Echidna) ['a' .. 'g'] @?= ["abc", "de", "fg"]
      splitAmong [Echidna, Medusish, Echidna, Medusish] ['a' .. 'e'] @?= ["abc", "abc", "de", "de"]
      splitAmong [Echidna, Medusish, Medusish] ['a'] @?= ["a", "a", ""]
      splitAmong [Echidna, Foundry, Echidna, Foundry] ['a' .. 'c'] @?= ["ab", "abc", "c", "abc"]
      splitAmong [] ['a'] @?= []
  , testCase "an echidna-deep worker begins where kept sequences ended, and changes nothing for the others" $ when Evm2.available $ do
      let campaign cores numbers = do
            made@(env, _, _) <- prepare "cores/Cores.sol" "Far" FastEvm $ \conf ->
              conf { cores, workers = Just 2, seqLen = 100, testLimit = 60000, sourceNumbers = Just False }
            forM_ numbers (`fuzzAs` made)
            pure env
          farTest env = filter ((== "(\"far\",[])") . show . (.testType)) <$> traverse readIORef env.testRefs
      alone <- campaign [] [0]
      map didFail <$> farTest alone >>= (@?= [False])
      -- first the echidna worker, whose last sequences the other one begins at
      env <- campaign [Echidna, EchidnaDeep] [0, 1]
      plain <- readIORef alone.corpusRef
      readIORef env.corpusRef >>= (@?= plain)
      map (\test -> (didFail test, test.workerId, length test.reproducer > 150)) <$> farTest env >>= (@?= [(True, Just 1, True)])
      own <- map snd . toList <$> readIORef (corpusFor env EchidnaDeep)
      assertBool "nothing was kept, or calls before a start" $ not (null own) && all ((<= 100) . length) own
      -- and the other way round: it does what it does alone
      other <- campaign [Echidna, EchidnaDeep] [1, 0]
      readIORef other.corpusRef >>= (@?= plain)
      kept <- maybe (pure mempty) readIORef other.starts
      assertBool "no states, or too long a way to one" $ not (null kept) && all ((<= 400) . length . (.calls)) kept
  , testCase "each kind has a corpus of its own" $ do
      -- by the rules of an echidna worker, so that only the corpus differs
      campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf ->
        conf { cores = [Echidna, Medusish], medusishRules = rulesOf Echidna, workers = Just 2, testLimit = 2000 }
      let sizes = (,) <$> (length <$> readIORef env.corpusRef) <*> (length <$> readIORef (corpusFor env Medusish))
      fuzzAs 1 campaign
      (none, some) <- sizes
      none @?= 0
      assertBool "the medusish worker kept nothing" $ some > 0
      fuzzAs 0 campaign
      (_, after) <- sizes
      after @?= some
      -- on its own the echidna worker finds what it needs
      other@(env', _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 2000 }
      fuzzAs 0 other
      kept <- length <$> readIORef env'.corpusRef
      assertBool "the echidna worker kept nothing" $ kept > 0
      length <$> readIORef (corpusFor env' Medusish) >>= (@?= 0)
  , testCase "the calls of each function for each kind" $ do
      let calls n = LogicalCoverage $ Map.singleton "f()" CallStats
            { totalCalls = n, successCalls = n, failedCalls = 0, calldataLenMin = Nothing, calldataLenMax = Nothing
            , revertReasons = mempty, argStatsSuccess = [], argStatsFailure = [] }
          -- the last one is no fuzz worker
          states = [ initialWorkerState { workerId, logicalCoverage = calls n } | (workerId, n) <- zip [0 ..] [1, 2, 4, 8, 16] ]
          conf = defaultConfig.campaignConf { cores = [Echidna, Foundry], workers = Just 4 }
      logicalCoverageByCore conf states @?= Map.fromList [("echidna", calls 5), ("foundry", calls 10)]
  , testCase "the end report has a line for each kind when there are several" $ do
      let report cores = do
            (env, state) <- runContract "cores/Cores.sol" (Just "Steps") (overrideQuiet defaultConfig)
              { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
              , campaignConf = defaultConfig.campaignConf { cores, sourceNumbers = Just False, engine = Hevm, seed = Just 7, testLimit = 1000, shrinkLimit = 0 }
              } FuzzWorker
            lines <$> runReaderT (ppCampaign [state]) env
      plain <- report []
      report [Echidna] >>= (@?= plain)
      several <- report [Echidna, Medusish]
      map (takeWhile (/= ',')) (filter (`notElem` plain) several) @?=
        ["Corpus size: " <> drop 13 (concat $ filter ("Corpus size: " `isPrefixOf`) plain) <> " echidna + 0 medusish", "echidna: workers 1", "medusish: workers 0"
        , "Found by: fourth(uint16[]): echidna after 11 calls of a worker", "Failures found by: only echidna 1"]
  , testCase "a failure belongs to the first worker that found it" $ do
      env@(theEnv, vm, dict) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { workers = Just 2, shrinkLimit = 200, testLimit = 4000 }
      fuzzAs 0 env
      failed <- filter didFail <$> traverse readIORef theEnv.testRefs
      let calls = concat $ take 1 [ test.reproducer | test <- failed, not (null test.reproducer) ]
      assertBool "no failure to replay" $ not (null calls)
      -- both replay it at the same time in a new campaign
      (again, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { workers = Just 2, shrinkLimit = 200 }
      owners <- newIORef Map.empty
      told <- atomically $ dupTChan again.eventQueue
      ends <- forM [0, 1] $ \number -> do
        bus <- newBroadcastTChanIO
        stateRef <- newIORef initialWorkerState
        end <- newEmptyMVar
        void $ forkFinally (runAgent (FuzzerAgent number number vm dict [("", pure $ Just calls)] 200 stateRef True) bus again) (putMVar end)
        pure end
      let watch = do
            tests <- traverse readIORef again.testRefs
            modifyIORef' owners $ Map.unionWith Set.union $
              Map.fromList [ (show test.testType, Set.fromList $ toList test.workerId) | test <- tests, didFail test ]
            running <- or <$> traverse isEmptyMVar ends
            when running $ threadDelay 100 >> watch
      watch
      traverse takeMVar ends >>= mapM_ (either throwIO pure)
      seen <- readIORef owners
      assertBool "nothing failed" $ not (Map.null seen)
      Map.filter ((/= 1) . Set.size) seen @?= Map.empty
      events <- allOf told
      let falsified = [ show test.testType | (_, WorkerEvent _ _ (TestFalsified test)) <- events ]
      sort falsified @?= Map.keys seen
  , testCase "what a worker made of a test that is no longer its own is dropped" $ do
      (env, _, dict) <- prepare "cores/Cores.sol" "Steps" Hevm id
      testRef <- maybe (assertFailure "no tests") pure $ listToMaybe env.testRefs
      let change by = modifyIORef' testRef $ \test -> test { state = Large by, workerId = Just by }
          state = initialWorkerState { genDict = dict } :: WorkerState
          update f = void $ evalRandT (runReaderT (runStateT (updateTests f) state) env) (mkStdGen 1)
          this test = test.testType
      first <- this <$> readIORef testRef
      -- another worker finds the failure, then a third one takes over its shrinking
      forM_ [1, 2] $ \other -> do
        update $ \test -> if this test /= first then pure Nothing else
          Just test { state = Large 99, workerId = Just 0 } <$ liftIO (change other)
        (.workerId) <$> readIORef testRef >>= (@?= Just other)
  , testCase "an echidna worker finds the same beside another kind" $ when Evm2.available $ do
      let corpusOf cores workersBefore = do
            campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf -> conf { cores, sourceNumbers = Just False, workers = Just 2, testLimit = 20000 }
            mapM_ (`fuzzAs` campaign) workersBefore
            fuzzAs 0 campaign
            points <- readPrimVar env.coveragePoints
            (, points) <$> readIORef env.corpusRef
      -- on its own, with what is new to all workers
      alone@(corpus, points) <- corpusOf [] []
      assertBool "too little was found" $ length corpus > 3
      -- with what is new to its kind; then after a medusish worker found the same or more
      corpusOf [Echidna, Medusish] [] >>= (@?= alone)
      (beside, more) <- corpusOf [Echidna, Medusish] [1]
      beside @?= corpus
      assertBool "the coverage of all lost something" $ more >= points
  ]
  where
  parse yaml = (\(EConfigWithUsage conf _ _) -> conf) <$> Y.decodeEither' (BS8.pack yaml)
  right yaml = either (assertFailure . show) pure (parse yaml)
  wrong yaml message = case parse yaml of
    Left e -> assertBool (show e) $ message `isInfixOf` show e
    Right _ -> assertFailure $ "accepted: " <> yaml

type Campaign = (Env, VM Concrete, GenDict)

-- | A contract of this file, deployed.
prepare :: FilePath -> Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepare = prepareFor "assertion"

-- | The same for tests of another mode.
prepareFor :: String -> FilePath -> Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepareFor = prepareWith id

-- | With a change of the settings about the contracts too.
prepareWith :: (SolConf -> SolConf) -> String -> FilePath -> Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepareWith changeSol testMode path contract engine change = do
  let file = path :| []
      conf = overrideQuiet defaultConfig
        { solConf = changeSol defaultConfig.solConf { testMode, disableSlither = True }
        , campaignConf = change defaultConfig.campaignConf { engine, seqLen = 10, shrinkLimit = 0 }
        }
  buildOutput <- compileContracts conf.solConf file
  (vm, env, dict) <- prepareContract conf file buildOutput (Just contract) 7
  pure (env, vm, dict)

-- | All events that came into this channel.
allOf :: TChan a -> IO [a]
allOf channel = atomically (tryReadTChan channel) >>= maybe (pure []) (\event -> (event :) <$> allOf channel)

-- | Fuzz with one worker, to the limit of the campaign.
fuzzAs :: Int -> Campaign -> IO ()
fuzzAs number (env, vm, dict) = do
  bus <- newBroadcastTChanIO
  stateRef <- newIORef initialWorkerState
  runAgent (FuzzerAgent number number vm dict [] env.cfg.campaignConf.testLimit stateRef True) bus env

-- | A hash of everything that some 300 sequences leave behind: the corpus, the
-- failed tests with their calls, and how much was covered. The numbers in the
-- test are those from before there were kinds of workers.
fingerprint :: Engine -> IO W256
fingerprint engine = do
  (env, state) <- runContract "cores/Cores.sol" (Just "Steps") conf FuzzWorker
  corpus <- readIORef env.corpusRef
  tests <- traverse readIORef env.testRefs
  points <- readPrimVar env.coveragePoints
  edges <- readPrimVar env.coverageEdgePoints
  assertBool "too few sequences" $ state.ncallseqs >= 300
  assertBool "no sequence was kept" $ length corpus > 3
  assertBool "no test failed" $ any (not . null . (.reproducer)) tests
  pure $ keccak' $ encodeUtf8 $ T.pack $ show (toList corpus, (.reproducer) <$> tests, points, edges)
  where
  conf = overrideQuiet defaultConfig
    { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
    , campaignConf = defaultConfig.campaignConf
      { engine, seed = Just 7, seqLen = 20, testLimit = 300 * 21, shrinkLimit = 0 }
    }
