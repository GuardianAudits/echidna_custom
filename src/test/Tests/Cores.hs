-- | Workers of different kinds in one campaign, see "Echidna.Types.Core".
module Tests.Cores (coreTests, Campaign, prepare, fuzzAs) where

import Control.Concurrent.STM (newBroadcastTChanIO)
import Control.Monad (when)
import Control.Monad.Reader (runReaderT)
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Primitive.PrimVar (readPrimVar)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Y
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import EVM.Types (VM, VMType(Concrete), W256, keccak')

import Common (overrideQuiet, runContract, solcV, withSolcVersion)
import Echidna (prepareContract)
import Echidna.ABI (GenDict)
import Echidna.Agent.Fuzzer (FuzzerAgent(..))
import Echidna.Config (checkCores, defaultConfig)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Solidity (compileContracts)
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Core (CoreKind(..), Rules(..), coreOf, rulesOf, splitAmong, switches, switchesOff)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..))
import Echidna.Types.Worker (WorkerType(..))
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
      wrong "cores: [medusa]" "unknown kind of worker"
      wrong "switchesOff: [arithmetics]" "unknown rule"
  , testCase "what other kinds of workers cannot have is refused" $ do
      let refused yaml = either id (const "nothing") . checkCores <$> right yaml
      refused "cores: [echidna, medusish]" >>= (@?= "medusish workers are not finished yet")
      refused "cores: [foundry]\nengine: hevm" >>= (@?= "foundry workers need engine: evm2")
      refused "cores: [echidna]\nengine: hevm" >>= (@?= "nothing")
      when Evm2.available $ do
        let foundry more = refused $ "cores: [echidna, foundry]\nengine: evm2" <> more
        foundry "" >>= (@?= "nothing")
        foundry "\ncoverage: false" >>= (@?= "foundry workers need coverage: true")
        foundry "\nallEvents: true" >>= (@?= "foundry workers need allEvents: false, with it every call runs in hevm")
        foundry "\nworkers: 2\ncluster:\n  isolated: true" >>= (@?= "nothing")
        refused "cores: [foundry, echidna]\nengine: evm2\nworkers: 1\ncluster:\n  isolated: true"
          >>= (@?= "a shard with foundry workers needs an echidna worker too, to replay what other shards found")
  , testCase "every kind replays all sequences" $ do
      splitAmong (replicate 3 Echidna) ['a' .. 'g'] @?= ["abc", "de", "fg"]
      splitAmong [Echidna, Medusish, Echidna, Medusish] ['a' .. 'e'] @?= ["abc", "abc", "de", "de"]
      splitAmong [Echidna, Medusish, Medusish] ['a'] @?= ["a", "a", ""]
      splitAmong [Echidna, Foundry, Echidna, Foundry] ['a' .. 'c'] @?= ["ab", "abc", "c", "abc"]
      splitAmong [] ['a'] @?= []
  , testCase "each kind has a corpus of its own" $ do
      -- by the rules of an echidna worker, so that only the corpus differs
      campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf ->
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
      other@(env', _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 2000 }
      fuzzAs 0 other
      kept <- length <$> readIORef env'.corpusRef
      assertBool "the echidna worker kept nothing" $ kept > 0
      length <$> readIORef env'.medusishCorpusRef >>= (@?= 0)
  , testCase "the end report has a line for each kind when there are several" $ do
      let report cores = do
            (env, state) <- runContract "cores/Cores.sol" (Just "Steps") (overrideQuiet defaultConfig)
              { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
              , campaignConf = defaultConfig.campaignConf { cores, engine = Hevm, seed = Just 7, testLimit = 1000, shrinkLimit = 0 }
              } FuzzWorker
            lines <$> runReaderT (ppCampaign [state]) env
      plain <- report []
      report [Echidna] >>= (@?= plain)
      several <- report [Echidna, Medusish]
      map (takeWhile (/= ',')) (filter (`notElem` plain) several) @?=
        ["Corpus size: " <> drop 13 (concat $ filter ("Corpus size: " `isPrefixOf`) plain) <> " echidna + 0 medusish", "echidna: workers 1", "medusish: workers 0"]
  , testCase "an echidna worker finds the same beside another kind" $ when Evm2.available $ do
      let corpusOf cores workersBefore = do
            campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf -> conf { cores, workers = Just 2, testLimit = 20000 }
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
prepare path contract engine change = do
  let file = path :| []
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
