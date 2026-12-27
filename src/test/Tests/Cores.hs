{-# LANGUAGE DerivingStrategies #-}

-- | Workers of different kinds in one campaign, see "Echidna.Types.Core".
module Tests.Cores (coreTests) where

import Control.Concurrent.STM (STM, TChan, atomically, dupTChan, newBroadcastTChanIO, tryReadTChan)
import Control.Monad (forM_, replicateM, void, when)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Random.Strict (MonadRandom, Rand, RandT, StdGen, evalRand, evalRandT, mkStdGen)
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.State.Strict (MonadIO(..), StateT, evalStateT, gets, state)
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (toList)
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (genericLength, isInfixOf)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map qualified as Map
import Data.Maybe (isNothing)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Y
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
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
import Echidna.Execution (callseqDeciding, callseqFrom)
import Echidna.Mutator.Medusish (Slot(..), Strategy(..), arrange, medusishBase, pickStrategy, strategies)
import Echidna.Output.Corpus (loadTxs, saveCorpusEvent)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Cluster (SequenceOrigin(Generated))
import Echidna.Types.Core (CoreKind(..), Keep(..), Rules(..), coreOf, rulesOf, splitAmong, switches, switchesOff)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..))
import Echidna.Types.Worker (WorkerType(..))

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
      both.campaignConf.medusishRules @?= rulesOf Medusish
      less <- right "cores: [medusish]\nswitchesOff: [arithmetic, freshShare]"
      less.campaignConf.medusishRules @?= (rulesOf Medusish) { arithmetic = False, freshShare = 0 }
      -- with everything off nothing is left of the other kind
      switchesOff (fst <$> switches) (rulesOf Medusish) @?= Right (rulesOf Echidna)
      wrong "cores: [medusa]" "unknown kind of worker"
      wrong "switchesOff: [arithmetics]" "unknown rule"
  , testCase "what medusish workers cannot have is refused" $ do
      let refused yaml = either id (const "nothing") . checkCores <$> right yaml
      refused "cores: [medusish]\nengine: hevm" >>= (@?= "medusish workers need engine: evm2")
      refused "cores: [echidna]\nengine: hevm" >>= (@?= "nothing")
      when Evm2.available $ do
        refused "cores: [echidna, medusish]\nengine: evm2" >>= (@?= "nothing")
        refused "cores: [medusish]\nengine: evm2\ncluster:\n  isolated: true" >>= (@?= "medusish workers do not work in a cluster yet")
  , testCase "every kind replays all sequences" $ do
      splitAmong (replicate 3 Echidna) ['a' .. 'g'] @?= ["abc", "de", "fg"]
      splitAmong [Echidna, Medusish, Echidna, Medusish] ['a' .. 'e'] @?= ["abc", "abc", "de", "de"]
      splitAmong [Echidna, Medusish, Medusish] ['a'] @?= ["a", "a", ""]
      splitAmong [] ['a'] @?= []
  , testCase "each kind has a corpus of its own" $ do
      -- by the rules of an echidna worker, so that only the corpus differs
      campaign@(env, _, _) <- prepare "Steps" Hevm $ \conf ->
        conf { cores = [Echidna, Medusish], medusishRules = rulesOf Echidna, workers = Just 2, testLimit = 2000 }
      let sizes = (,) <$> (length <$> readIORef env.corpusRef) <*> (length <$> readIORef env.medusishCorpusRef)
      fuzzAs 1 campaign
      (none, some) <- sizes
      none @?= 0
      assertBool "the medusish worker kept nothing" $ some > 0
      fuzzAs 0 campaign
      (_, after) <- sizes
      after @?= some
      -- on its own the echidna worker finds what it needs
      other@(env', _, _) <- prepare "Steps" Hevm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 2000 }
      fuzzAs 0 other
      kept <- length <$> readIORef env'.corpusRef
      assertBool "the echidna worker kept nothing" $ kept > 0
      length <$> readIORef env'.medusishCorpusRef >>= (@?= 0)
  , testCase "an echidna worker finds the same beside another kind" $ when Evm2.available $ do
      let corpusOf cores workersBefore = do
            campaign@(env, _, _) <- prepare "Steps" FastEvm $ \conf -> conf { cores, workers = Just 2, testLimit = 20000 }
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
  , testCase "a sequence is kept up to each call that found something" $
      withSystemTempDirectory "corpus" $ \dir -> do
        campaign@(env, vm, _) <- prepare "Finds" Hevm $ \conf -> conf { corpusDir = Just dir }
        events <- atomically $ dupTChan env.eventQueue
        let calls = [call "plain" 1, call "plain" 2, call "branch" 7, call "plain" 3, call "plain" 4]
            run = void . callseqFrom Generated (pure ()) vm
        asWorker (rulesOf Echidna) { keep = UpToFinding } campaign $ do
          -- everything but the two branches is known after this
          run $ [call name x | name <- ["plain", "branch"], x <- [0, 1, 1]] <> [call "plain" 1]
          liftIO $ writeIORef env.medusishCorpusRef mempty
          void $ liftIO $ atomically $ flushTChan events
          run calls
          run calls -- nothing is new any more
        -- it was the second sequence, which is its weight
        readIORef env.medusishCorpusRef >>= (@?= [(2, take 3 calls)]) . toList
        length <$> readIORef env.corpusRef >>= (@?= 0)
        atomically (flushTChan events) >>= mapM_ (saveCorpusEvent env)
        map snd <$> loadTxs (dir </> "coverage") >>= (@?= [take 3 calls])
  , testCase "two finds of one sequence are two entries and one file" $
      withSystemTempDirectory "corpus" $ \dir -> do
        campaign@(env, vm, _) <- prepare "Finds" Hevm $ \conf -> conf { corpusDir = Just dir }
        events <- atomically $ dupTChan env.eventQueue
        let calls = [call "plain" 1, call "branch" 7, call "plain" 2, call "branch" 9, call "plain" 3]
            run = void . callseqFrom Generated (pure ()) vm
        asWorker (rulesOf Echidna) { keep = UpToFinding } campaign $ do
          run $ [call name x | name <- ["plain", "branch"], x <- [0, 1, 1]] <> [call "plain" 1]
          liftIO $ writeIORef env.medusishCorpusRef mempty
          void $ liftIO $ atomically $ flushTChan events
          run calls
        readIORef env.medusishCorpusRef >>= (@?= [(2, take 2 calls), (2, take 4 calls)]) . toList
        atomically (flushTChan events) >>= mapM_ (saveCorpusEvent env)
        map snd <$> loadTxs (dir </> "coverage") >>= (@?= [take 4 calls])
  , testCase "the four ways to use the corpus" $ do
      let short = ["a1", "a2", "a3", "a4"]
          long = ["b1", "b2", "b3", "b4", "b5", "b6"]
          free n = replicate n "."
          padded names = names <> free (10 - length names)
          -- everything that 5,000 draws give, for a first entry and a second one
          shapes strategy seqLen first second = Set.fromList
            [ evalRand (layOut strategy seqLen [first, second]) (mkStdGen seed) | seed <- [1 .. 5000] ]
      shapes Head 10 short long @?= Set.fromList [padded short]
      shapes Tail 10 short long @?= Set.fromList [free (10 - n) <> drop (4 - n) short | n <- [1 .. 4]]
      shapes Splice 10 short long @?= Set.fromList
        [padded $ take n short <> drop (6 - m) long | n <- [1 .. 4], m <- [0 .. 6]]
      shapes Interleave 10 short long @?= Set.fromList
        [ padded $ concat [take 1 (drop i (take n short)) <> take 1 (drop i (take m long)) | i <- [0 .. 5]]
        | n <- [1 .. 4], m <- [0 .. 6] ]
      -- entries that do not fit are cut
      shapes Head 3 short long @?= Set.fromList [["a1", "a2", "a3"]]
      shapes Tail 3 short long @?= Set.fromList [free (3 - n) <> drop (4 - n) short | n <- [1 .. 3]]
      shapes Splice 3 short long @?= Set.fromList
        [take 3 $ take n short <> drop (6 - m) long <> free 3 | n <- [1 .. 3], m <- [0 .. 3 - n]]
  , testCase "how often each way is taken" $ do
      let draws = evalRand (replicateM 100000 $ pickStrategy 0.3) (mkStdGen 1)
          share picked = genericLength (filter picked draws) / 100000 :: Double
          near expected got = assertBool (show (expected, got)) $ abs (expected - got) < 0.01
      near 0.3 $ share isNothing
      let total = sum $ snd <$> strategies
      forM_ strategies $ \(strategy, weight) ->
        near (0.7 * fromRational (weight / total)) $ share (== Just strategy)
      share (const True) @?= 1
      -- without a corpus everything is fresh
      evalRand (medusishBase 0 5 mempty) (mkStdGen 1) @?= (replicate 5 Fresh, False)
  , testCase "a returned value is there for the next call and gone after the sequence" $ do
      let both engine = do
            (before, during, after) <- learnedBy (rulesOf Medusish) { keep = AllCalls } engine
            -- before the first call, before the second and before the third
            during @?= [(False, False, 0), (True, False, 0), (True, False, 1)]
            after @?= before
      both Hevm
      when Evm2.available $ both FastEvm
  , testCase "an echidna worker learns at the end, from events too, and keeps it" $ do
      (before, during, (values, wholeCalls)) <- learnedBy (rulesOf Echidna) Hevm
      during @?= [(False, False, 0), (False, False, 0), (False, False, 0)]
      let new = Set.map toInteger $ values `Set.difference` fst before
      new @?= Set.fromList [1111111116, 2222222227]
      assertBool "no whole call was kept" $ wholeCalls > snd before
  , testCase "with noEvents switched off a medusish worker learns from events" $ do
      (before, during, after) <- learnedBy (rulesOf Medusish) { keep = AllCalls, learnEvents = True } Hevm
      during @?= [(False, False, 0), (True, True, 0), (True, True, 1)]
      after @?= before
  , testCase "a medusish worker fuzzes with its corpus" $ do
      campaign@(env, _, _) <- prepare "Steps" Hevm $ \conf -> conf { cores = [Medusish], testLimit = 20000 }
      fuzzAs 0 campaign
      tests <- traverse readIORef env.testRefs
      assertBool "no test failed" $ any (not . null . (.reproducer)) tests
  ]
  where
  parse yaml = (\(EConfigWithUsage conf _ _) -> conf) <$> Y.decodeEither' (BS8.pack yaml)
  right yaml = either (assertFailure . show) pure (parse yaml)
  wrong yaml message = case parse yaml of
    Left e -> assertBool (show e) $ message `isInfixOf` show e
    Right _ -> assertFailure $ "accepted: " <> yaml

type Campaign = (Env, VM Concrete, GenDict)

-- | A contract of Cores.sol, deployed.
prepare :: Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepare contract engine change = do
  let file = "cores/Cores.sol" :| []
      conf = overrideQuiet defaultConfig
        { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
        , campaignConf = change defaultConfig.campaignConf { engine, seqLen = 10, shrinkLimit = 0 }
        }
  buildOutput <- compileContracts conf.solConf file
  (vm, env, dict) <- prepareContract conf file buildOutput (Just contract) 7
  pure (env, vm, dict)

-- | Fuzz with one worker, to the limit of the campaign.
fuzzAs :: Int -> Campaign -> IO ()
fuzzAs number (env, vm, dict) = do
  bus <- newBroadcastTChanIO
  stateRef <- newIORef initialWorkerState
  runAgent (FuzzerAgent number number vm dict [] env.cfg.campaignConf.testLimit stateRef True) bus env

-- | Do something as a medusish worker with these rules.
asWorker :: Rules -> Campaign -> Worker a -> IO a
asWorker rules (env, _, dict) action = evalRandT unwrapped (mkStdGen 1)
  where
  start = initialWorkerState { genDict = dict, core = Medusish, rules } :: WorkerState
  Random unwrapped = runReaderT (evalStateT action start) env

type Worker = StateT WorkerState (ReaderT Env Random)

-- | Two modules of Echidna define the MonadThrow instance of RandT, and both
-- are visible here, so this one has its own.
newtype Random a = Random (RandT StdGen IO a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadRandom)

instance MonadThrow Random where
  throwM = Random . liftIO . throwM

-- | A call of the contract under test with one number.
call :: Text -> Integer -> Tx
call name x = Tx
  { call = SolCall (name, [AbiUInt 256 (fromInteger x)]), src = 0x10000, dst = defaultConfig.solConf.contractAddr
  , gas = defaultConfig.txConf.txGas, gasprice = 0, value = 0, delay = (0, 0) }

flushTChan :: TChan a -> STM [a]
flushTChan channel = tryReadTChan channel >>= maybe (pure []) (\first -> (first :) <$> flushTChan channel)

-- | Run three calls that return a value, tell one and make a contract. Gives
-- the numbers and the count of whole calls in the dictionary before and
-- after, and before each call: whether the returned value is there, whether
-- the one of the event is, and how many addresses more than at the start.
learnedBy :: Rules -> Engine -> IO ((Set.Set W256, Int), [(Bool, Bool, Int)], (Set.Set W256, Int))
learnedBy rules engine = do
  campaign@(_, vm, dict) <- prepare "Tells" engine id
  duringRef <- newIORef []
  let look known = (known.dictValues, sum $ length <$> known.wholeCalls)
      addresses known = maybe 0 length $ Map.lookup AbiAddressType known.constants
      looking next = do
        known <- gets (.genDict)
        let has x = x `Set.member` known.dictValues
              && maybe False (AbiUInt 256 (fromIntegral x) `Set.member`) (Map.lookup (AbiUIntType 256) known.constants)
        liftIO $ modifyIORef duringRef ((has 2222222227, has 1111111116, addresses known - addresses dict) :)
        pure next
  after <- asWorker rules campaign $ do
    void $ callseqDeciding Generated (pure ()) vm $ looking <$> [call "tell" 5, call "make" 0, call "make" 0]
    gets (.genDict)
  during <- readIORef duringRef
  pure (look dict, reverse during, look after)

-- | The places of a sequence that is made of these entries, by the names of
-- the calls, and a point for a fresh call.
layOut :: Strategy -> Int -> [[Text]] -> Rand StdGen [Text]
layOut strategy seqLen = evalStateT $ map name <$> arrange strategy seqLen nextEntry
  where
  nextEntry = state $ \case
    entry : others -> (map (`call` 0) entry, others)
    [] -> error "more than two entries"
  name = \case
    Kept Tx { call = SolCall (function, _) } -> function
    Kept _ -> "?"
    Fresh -> "."

-- | A hash of everything that some 300 sequences leave behind: the corpus, the
-- failed tests with their calls, and how much was covered. The numbers in the
-- test are those from before there were kinds of workers.
fingerprint :: Engine -> IO W256
fingerprint engine = do
  (env, end) <- runContract "cores/Cores.sol" (Just "Steps") conf FuzzWorker
  corpus <- readIORef env.corpusRef
  tests <- traverse readIORef env.testRefs
  points <- readPrimVar env.coveragePoints
  edges <- readPrimVar env.coverageEdgePoints
  assertBool "too few sequences" $ end.ncallseqs >= 300
  assertBool "no sequence was kept" $ length corpus > 3
  assertBool "no test failed" $ any (not . null . (.reproducer)) tests
  pure $ keccak' $ encodeUtf8 $ T.pack $ show (toList corpus, (.reproducer) <$> tests, points, edges)
  where
  conf = overrideQuiet defaultConfig
    { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
    , campaignConf = defaultConfig.campaignConf
      { engine, seed = Just 7, seqLen = 20, testLimit = 300 * 21, shrinkLimit = 0 }
    }
