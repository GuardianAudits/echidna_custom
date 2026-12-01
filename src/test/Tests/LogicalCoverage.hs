module Tests.LogicalCoverage (logicalCoverageTests) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, assertEqual, assertFailure)

import Common (runContract, solcV, testConfig, withSolcVersion)
import Echidna.LogicalCoverage.Types (CallStats(..), LogicalCoverage(..))
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..))
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Worker (WorkerType(..))

logicalCoverageTests :: TestTree
logicalCoverageTests = testGroup "Logical coverage tests"
  [ testCase "records successes and known revert reasons" $
      withSolcVersion (Just (>= solcV (0, 8, 4))) $ do
        let cfg = testConfig
              { campaignConf = testConfig.campaignConf
                  { testLimit = 300
                  , shrinkLimit = 0
                  , seed = Just 1
                  , logicalCoverage = True
                  }
              }
        (_env, st) <- runContract
          "logicalcoverage/LogicalCoverageTest.sol"
          (Just "LogicalCoverageTest")
          cfg
          FuzzWorker
        let LogicalCoverage methods = st.logicalCoverage

            lookupMethod :: Text -> IO CallStats
            lookupMethod suffix =
              case filter (\(k, _) -> suffix `T.isSuffixOf` k) (Map.toList methods) of
                [(_, stats)] -> pure stats
                [] -> assertFailure $
                  "missing method ending with " <> show suffix
                  <> "; have: " <> show (Map.keys methods)
                xs -> assertFailure $
                  "ambiguous method " <> show suffix <> ": " <> show (map fst xs)

        ok <- lookupMethod ".alwaysSucceeds()"
        assertBool "alwaysSucceeds should be called" $ ok.totalCalls > 0
        assertEqual "alwaysSucceeds successes" ok.totalCalls ok.successCalls
        assertEqual "alwaysSucceeds failures" 0 ok.failedCalls
        assertEqual "alwaysSucceeds reasons" Map.empty ok.revertReasons

        custom <- lookupMethod ".alwaysRevertsCustom()"
        assertBool "alwaysRevertsCustom should be called" $ custom.totalCalls > 0
        assertEqual "alwaysRevertsCustom successes" 0 custom.successCalls
        assertEqual "alwaysRevertsCustom failures" custom.totalCalls custom.failedCalls
        assertEqual "alwaysRevertsCustom total reasons"
          custom.failedCalls
          (sum custom.revertReasons)
        assertEqual "ForcedRevert custom error"
          (Just custom.failedCalls)
          (Map.lookup "CustomError(0xbafdf7ca)" custom.revertReasons)

        req <- lookupMethod ".alwaysRevertsRequire()"
        assertBool "alwaysRevertsRequire should be called" $ req.totalCalls > 0
        assertEqual "alwaysRevertsRequire successes" 0 req.successCalls
        assertEqual "alwaysRevertsRequire failures" req.totalCalls req.failedCalls
        assertEqual "forced require string"
          (Just req.failedCalls)
          (Map.lookup "Error(\"forced require\")" req.revertReasons)
  ]
