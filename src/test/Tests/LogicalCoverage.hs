module Tests.LogicalCoverage (logicalCoverageTests) where

import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, assertEqual, assertFailure)

import Common (runContract, solcV, testConfig, withSolcVersion)
import Data.IntMap.Strict qualified as IntMap
import Echidna.LogicalCoverage.Types
  ( CallStats(..), LogicalCoverage(..), ParamStats(..)
  , addToBands, bandOf, bandsToList, emptyLogicalCoverage, mergeLogicalCoverage
  )
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..))
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Worker (WorkerType(..))

logicalCoverageTests :: TestTree
logicalCoverageTests = testGroup "Logical coverage tests"
  [ testCase "bit-length bands" $ do
      assertEqual "0" 0 (bandOf 0)
      assertEqual "1" 1 (bandOf 1)
      assertEqual "255" 1 (bandOf 255)
      assertEqual "256" 2 (bandOf 256)
      assertEqual "2^64-1" 8 (bandOf (2 ^ (64 :: Int) - 1))
      assertEqual "2^64" 9 (bandOf (2 ^ (64 :: Int)))
      assertEqual "2^256-1" 32 (bandOf (2 ^ (256 :: Int) - 1))
      assertEqual "-300 uses the absolute value" 2 (bandOf (-300))
      let bands = foldr addToBands mempty [0, 1, 255, 256, 2 ^ (256 :: Int) - 1]
      assertEqual "list has 33 bands" 33 (length (bandsToList bands))
      assertEqual "counts" ([1, 2, 1] <> replicate 29 0 <> [1]) (bandsToList bands)
  , testCase "merging sums bands" $ do
      let one band = emptyLogicalCoverage
            { protocolCalls = Map.singleton "T.f(uint256)" CallStats
                { totalCalls = 1, successCalls = 1, failedCalls = 0
                , calldataLenMin = Just 36, calldataLenMax = Just 36, revertReasons = mempty
                , argStatsSuccess = [ParamNumeric 1 1 1 (IntMap.singleton band 1) 0]
                , argStatsFailure = []
                }
            }
          merged = mergeLogicalCoverage 10 [one 1, one 1, one 5]
      case Map.lookup "T.f(uint256)" merged.protocolCalls of
        Just st -> do
          assertEqual "calls" 3 st.totalCalls
          case st.argStatsSuccess of
            [p@ParamNumeric{}] -> assertEqual "bands" (IntMap.fromList [(1, 2), (5, 1)]) p.bands
            other -> assertFailure ("unexpected stats " <> show other)
        Nothing -> assertFailure "merged call missing"
  , testCase "records the values the protocol receives" $
      withSolcVersion (Just (>= solcV (0, 8, 4))) $ do
        let cfg = testConfig
              { campaignConf = testConfig.campaignConf
                  { testLimit = 1000
                  , shrinkLimit = 0
                  , seed = Just 1
                  , logicalCoverage = True
                  }
              }
        (_env, st) <- runContract
          "logicalcoverage/ProtocolCallsTest.sol"
          (Just "ProtocolCallsTest")
          cfg
          FuzzWorker
        let calls = st.logicalCoverage.protocolCalls
        assertEqual "only Target.setValue is a protocol call"
          ["Target.setValue(uint256)"] (Map.keys calls)
        setValue <- maybe (assertFailure "Target.setValue missing") pure
          (Map.lookup "Target.setValue(uint256)" calls)
        assertBool "some calls succeed" $ setValue.successCalls > 0
        assertBool "some calls fail" $ setValue.failedCalls > 0
        assertEqual "every failure has a reason" setValue.failedCalls (sum setValue.revertReasons)
        assertBool "failures are TooBig" $
          all ("CustomError(" `T.isPrefixOf`) (Map.keys setValue.revertReasons)
        -- The harness clamps every seed below 2000: the stats must show the
        -- clamped values, never a raw seed.
        case (setValue.argStatsSuccess, setValue.argStatsFailure) of
          ([ok@ParamNumeric{}], [bad@ParamNumeric{}]) -> do
            assertBool "successes are at most 1000" $ ok.maxValue <= 1000
            assertBool "failures are above 1000" $ bad.minValue > 1000
            assertBool "failures are below 2000" $ bad.maxValue < 2000
            assertEqual "bands count every success" ok.count (sum (bandsToList ok.bands))
            assertBool "no value above 16 bits" $
              all (all (== 0) . drop 3 . bandsToList) [ok.bands, bad.bands]
          other -> assertFailure ("unexpected argument stats " <> show other)
        assertBool "harness methods are still recorded" $
          any ("fuzz_forward(uint256)" `T.isSuffixOf`) (Map.keys st.logicalCoverage.methods)
  , testCase "records successes and known revert reasons" $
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
