-- | Workers of different kinds in one campaign, see "Echidna.Types.Core".
module Tests.Cores (coreTests) where

import Control.Monad (when)
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (toList)
import Data.IORef (readIORef)
import Data.List (isInfixOf)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Yaml qualified as Y
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import EVM.Types (W256, keccak')

import Common (overrideQuiet, runContract, solcV, withSolcVersion)
import Echidna.Config (checkCores, defaultConfig)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..))
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Core (CoreKind(..), Rules(..), coreOf, rulesOf, switches, switchesOff)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..))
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
  ]
  where
  parse yaml = (\(EConfigWithUsage conf _ _) -> conf) <$> Y.decodeEither' (BS8.pack yaml)
  right yaml = either (assertFailure . show) pure (parse yaml)
  wrong yaml message = case parse yaml of
    Left e -> assertBool (show e) $ message `isInfixOf` show e
    Right _ -> assertFailure $ "accepted: " <> yaml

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
