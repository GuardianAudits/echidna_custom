-- | Whole campaigns of workers of deep kinds that need a number from the storage, with and
-- without the rules of @stored@. Empty in a build without evm2.
module Tests.StoredNumbersIntegration (storedNumbersIntegrationTests) where

import Control.Monad (forM_)
import Data.IORef (readIORef)
import Data.List (isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text, unpack)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Common (overrideQuiet, passed, runContract, solcV, solved, solvedUsing, withSolcVersion)
import Echidna.Config (parseConfig)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Types.Campaign (CampaignConf(..), WorkerState)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Worker (WorkerType(..))

storedNumbersIntegrationTests :: TestTree
storedNumbersIntegrationTests = testGroup "Stored numbers in whole campaigns" $ if not Evm2.available then [] else
  [ testGroup (show kind) $ ($ kind) <$>
      [ finds "a field of a struct gets a stored number" struct "cores/stored-struct-on.yaml" [1 .. 3] ["setOraclePrice", "executeOrder"]
      , misses "without inStructs it does not" struct "cores/stored-struct.yaml"
      , finds "numbers written in place outlast a flood of new ones" noisy "cores/perp-noisy-on.yaml" [1 .. 4] ["bumpIndexPrice", "createOrder", "settle"]
      , misses "without byWriteKind the flood pushes them out" noisy "cores/perp-noisy-off.yaml"
      , finds "a contract without structs and floods is no harder with both rules" single "cores/perp-noisy-on.yaml" [1 .. 3] ["request", "fulfil"]
      ]
  | kind <- [EchidnaDeep, MedusishDeep]
  ]
  where
  struct = Target "cores/StoredStruct.sol" "StoredStruct" "property" "echidna_no_exact_trigger"
  noisy = Target "cores/PerpNoisyHarness.sol" "PerpNoisyHarness" "property" "echidna_never_exact_settle"
  single = Target "cores/Stored.sol" "Stored" "assertion" "fulfil"

-- | A file, its contract, the mode of its tests, and the test that has to fail.
data Target = Target FilePath Text String Text

-- | One of these seeds is enough. A seed does not fix a campaign of a deep kind: evm2 gives the
-- writes of a call in an order that differs from run to run, and a worker picks by position.
finds :: String -> Target -> FilePath -> [Int] -> [Text] -> CoreKind -> TestTree
finds name target@(Target _ _ _ test) config seeds needed kind = campaignCase name $ go seeds
  where
  go [] = assertFailure $ unpack test <> " did not fail with any of the seeds " <> show seeds
  go (seed : others) = do
    end <- campaign target config kind seed
    found <- solved test end
    if not found then go others else do
      open <- passed test end
      assertBool "it has calls but did not fail" $ not open
      forM_ needed $ \function ->
        solvedUsing function test end >>= assertBool ("no call of " <> unpack function <> " in the sequence")

-- | With the first seed of 'finds' and as many calls as it has for one seed.
misses :: String -> Target -> FilePath -> CoreKind -> TestTree
misses name target@(Target _ _ _ test) config kind = campaignCase name $
  campaign target config kind 1 >>= passed test >>= assertBool (unpack test <> " failed")

campaignCase :: String -> IO () -> TestTree
campaignCase name = testCase name . withSolcVersion (Just (>= solcV (0,8,0)))

-- | One worker of this kind, to the first failure or the limit. hevm agrees with evm2 all along.
campaign :: Target -> FilePath -> CoreKind -> Int -> IO (Env, WorkerState)
campaign (Target file contract testMode _) config kind seed = do
  parsed <- parseConfig config
  -- a name that the parser does not know would leave a rule at its default without a word
  parsed.badkeys @?= mempty
  let conf = overrideQuiet parsed.econfig
      with = conf
        { solConf = conf.solConf { testMode }
        , campaignConf = conf.campaignConf { cores = [kind], seed = Just seed }
        } :: EConfig
  end@(env, _) <- runContract file (Just contract) with FuzzWorker
  notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
  forM_ ["does not confirm", "DIFFERENT"] $ \text ->
    [ note | note <- Map.keys notes, text `isInfixOf` note ] @?= []
  pure end
