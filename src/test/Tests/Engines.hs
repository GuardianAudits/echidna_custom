-- | The evm2 engine next to hevm. Empty in a build without the engine.
module Tests.Engines (engineTests) where

import Control.Monad (unless)
import Data.Foldable (toList)
import Data.IORef (readIORef)
import Data.List (isInfixOf)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Vector.Unboxed qualified as VU
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import EVM.Solidity (CodeType)
import EVM.Types (W256)

import Common (overrideQuiet, passed, runContract, runContractOn, solcV, solved, testContractNamed, withSolcVersion)
import Echidna.Config (parseConfig)
import Echidna.Coverage.HitCounts (HitCountSnapshot(..), snapshotHitCounts)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Types.Campaign (CampaignConf(..), WorkerState)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Worker (WorkerType(..))

engineTests :: TestTree
engineTests = testGroup "Engine Tests" $ if not Evm2.available then [] else
  [ run "both engines on every call" "basic/Engines.sol" "Engines" "basic/engines-compare.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      , ("nested calls cost different gas", fmap not . noted "gas differs from hevm: deep")
      , ("nested calls cost different gas", fmap not . noted "gas differs from hevm: rec")
      ]
  , run "stores at accounts without code, both engines" "basic/engines-stores.sol" "Stores" "basic/engines-stores.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "recorded storage accesses, both engines" "basic/engines-record.sol" "Record" "basic/engines-record.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "calls with a gas price, both engines" "basic/engines-gasprice.sol" "GasPrice" "basic/engines-gasprice.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "checks by cheatcode, both engines" "basic/engines-asserts.sol" "Asserts" "basic/engines-asserts.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "property tests, both engines" "basic/engines-properties.sol" "Props" "basic/engines-properties.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      , ("echidna_small did not fail", solved "echidna_small")
      , ("a property test left something behind", passed "echidna_writes")
      ]
  , run "property tests in evm2" "basic/engines-properties.sol" "Props" "basic/engines-properties-evm2.yaml"
      [ ("echidna_small did not fail", solved "echidna_small")
      , ("hevm does not confirm it", fmap not . noted "does not confirm")
      , ("a sequence differs in hevm", fmap not . noted "DIFFERENT")
      , ("a property test left something behind", passed "echidna_writes")
      , ("a write stayed", passed "echidna_gas")
      , ("time went back", passed "echidna_time")
      , ("a property that has to revert did not", passed "echidna_revert_always")
      ]
  , run "sequences of evm2 run in hevm as well" "basic/Engines.sol" "Engines" "basic/engines-check.yaml"
      [ ("no sequence was checked", noted "checked in hevm, same")
      , ("hevm ends a sequence differently", fmap not . noted "DIFFERENT")
      ]
  , run "failures need hevm too" "basic/engines-failures.sol" "Failures" "basic/engines-failures.yaml"
      [ ("a failure of both engines was not found", solved "real")
      , ("a failure in a call that reverts was not found", solved "realRevert")
      , ("a failure that hevm does not have was reported", passed "evm2Only")
      , ("hevm was not asked", noted "hevm does not confirm the failure")
      , ("the difference did not show in a checked sequence", noted "checked in hevm, DIFFERENT")
      ]
  , countsOfBoth "hit counts, hevm and evm2 the same" "basic/engines-counts.sol" "Counts" $ \_ hevm evm2 -> do
      let units = Map.unionWith (++) (pure <$> hevm) (pure <$> evm2)
          differ = Map.keys $ Map.filter (\case [h, e] -> h /= e; _ -> True) units
      unless (null differ) $ assertFailure $ "different counts: " <> show differ
      assertBool "nothing was in a failed call" $ any (VU.any (> 0) . snd) hevm
  , countsOfBoth "hit counts of calls that run out of gas" "basic/engines-counts-gas.sol" "CountsGas" $ \broken hevm evm2 -> do
      Map.keys evm2 @?= Map.keys hevm
      let less = Map.filter (VU.any (/= 0)) $ Map.intersectionWith (\h e -> VU.zipWith (-) (fst h) (fst e)) hevm evm2
      assertBool "no frame was noted" $ broken > 0
      Map.size less @?= 1
      assertBool "more is missing than one entry for each frame" $ all (VU.all (\n -> n >= 0 && n <= broken)) less
      (snd <$> evm2) @?= (snd <$> hevm)
  ]
  where
  run name file contract config =
    testContractNamed name file (Just contract) (Just (>= solcV (0,8,25))) (Just config) False FuzzWorker

-- | For each unit how often every pc ran, and how often in failed calls.
type Counts = Map (CodeType, W256) (VU.Vector Int, VU.Vector Int)

-- | Fuzz a little, then run the sequences that were kept in each engine, and
-- nothing else. The check gets the number of frames that stopped inside a
-- block in evm2, the counts of hevm and those of evm2.
countsOfBoth :: String -> FilePath -> Text -> (Int -> Counts -> Counts -> IO ()) -> TestTree
countsOfBoth name file contract check = testCase name $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
  conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/engines-counts.yaml"
  let using engine testLimit = conf { campaignConf = conf.campaignConf { engine, testLimit } } :: EConfig
  (found, _) <- runContract file (Just contract) (using Hevm conf.campaignConf.testLimit) FuzzWorker
  corpus <- map (\(_, txs) -> ("", txs)) . toList <$> readIORef found.corpusRef
  assertBool "no sequence was kept" $ not (null corpus)
  let replay engine = do
        (env, _) <- runContractOn corpus file (Just contract) (using engine 0) FuzzWorker
        counts <- snapshotHitCounts env.coverageSlots
        notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
        pure (fmap (\snap -> (snap.execs, snap.failedExecs)) counts, notes)
  (hevm, _) <- replay Hevm
  (evm2, notes) <- replay FastEvm
  let times text = sum $ Map.filterWithKey (\what _ -> text `isInfixOf` what) notes
  -- those that end with INVALID at the top go to hevm
  assertBool "evm2 did not run most of the calls" $ 2 * times "given to hevm" < sum (length . snd <$> corpus)
  check (times "stopped inside a block") hevm evm2

-- | Whether the engine printed a line with this text.
noted :: String -> (Env, WorkerState) -> IO Bool
noted text (env, _) = case env.evm2 of
  Nothing -> pure False
  Just evm2 -> any (text `isInfixOf`) . Map.keys <$> readIORef evm2.notes
