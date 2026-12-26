-- | The evm2 engine next to hevm. Empty in a build without the engine.
module Tests.Engines (engineTests) where

import Data.IORef (readIORef)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Test.Tasty (TestTree, testGroup)

import Common (testContractNamed, solcV, solved, passed)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Types.Campaign (WorkerState)
import Echidna.Types.Config (Env(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Worker (WorkerType(..))

engineTests :: TestTree
engineTests = testGroup "Engine Tests" $ if not Evm2.available then [] else
  [ run "both engines on every call" "basic/Engines.sol" "Engines" "basic/engines-compare.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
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
  ]
  where
  run name file contract config =
    testContractNamed name file (Just contract) (Just (>= solcV (0,8,25))) (Just config) False FuzzWorker

-- | Whether the engine printed a line with this text.
noted :: String -> (Env, WorkerState) -> IO Bool
noted text (env, _) = case env.evm2 of
  Nothing -> pure False
  Just evm2 -> any (text `isInfixOf`) . Map.keys <$> readIORef evm2.notes
