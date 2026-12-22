module Tests.Launch (launchTests) where

import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import System.Process (readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import EVM.Solidity (BuildOutput(..), Contracts(..))

import Common (testConfig)
import Echidna.Cluster.Launch
import Echidna.Cluster.Launch.Scripts (shellQuote)
import Echidna.Cluster.Launch.Sync (missingHandlers)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Solidity (Filter(..))

-- | What needs no hosts. The rest is in tests/cluster/*_test.py.
launchTests :: TestTree
launchTests = testGroup "Cluster launcher"
  [ testCase "pool file" $ do
      parsePool "# all hosts\ncon1 workers=6 mem=9G rts=-M8G,-A16m dir=/data/runs # big\n\nuser@con2\n" @?= Right
        [ PoolHost { host = "con1", workers = Just 6, mem = Just "9G", rts = Just "-M8G -A16m", dir = "/data/runs" }
        , PoolHost { host = "user@con2", workers = Nothing, mem = Nothing, rts = Nothing, dir = "echidna-runs" } ]
      let refused what = assertBool what (isLeft (parsePool what))
      mapM_ refused [ "", "# none", "con1\ncon1", "-oProxyCommand=x", "a;b", "$(x)", "con1 workers=0", "con1 workers=x"
                    , "con1 mem=lots", "con1 cores=3", "con1 rts=;x", "con1 rts=-RTS", "con1 dir=../x", "con1 dir=-x" ]
  , testCase "which hosts can take a shard" $ do
      let gb n = n * 1024 * 1024
          free = Facts { machine = "m", system = "Linux-x86_64", cores = 6, load = 0.5, memTotal = gb 11, memFree = gb 10
                       , disk = gb 50, lockedBy = Nothing, busyWith = [], missingTools = [] }
          host = PoolHost { host = "a", workers = Nothing, mem = Nothing, rts = Nothing, dir = "d" }
          fits h f = judge h f == Nothing
      fits host free @?= True
      fits host free { memFree = gb 5 } @?= False   -- less than half
      fits host { mem = Just "4G" } free { memFree = gb 5 } @?= True
      fits host { mem = Just "9G" } free { memFree = gb 8 } @?= False
      -- of a percentage half is enough, as of the whole
      fits host { mem = Just "50%" } free { memFree = gb 3 } @?= True
      fits host { mem = Just "50%" } free { memFree = gb 2 } @?= False
      fits host free { load = 3.1 } @?= False
      fits host free { disk = gb 4 } @?= False
      fits host free { system = "Darwin-arm64" } @?= False
      fits host free { missingTools = ["tar"] } @?= False
      assertBool "locked" $ isJust $ judge host free { lockedBy = Just "r1" }
      assertBool "busy" $ isJust $ judge host free { busyWith = ["echidna"] }
      -- an answer that was cut off is not used
      parseFacts "machine=m\nsystem=Linux-x86_64\ncores=6" @?= Nothing
  , testCase "the launcher's own options do not reach the shards" $
      passThrough [ "a.sol", "--contract", "Fuzz", "--cluster-configs", "p-", "--cluster-pool=pool", "--cluster-pin"
                  , "--rpc-url", "https://key", "--seq-len=5", "--cluster-dry-run", "--reuse-build" ] ["a.sol"]
        @?= ["--contract", "Fuzz", "--seq-len=5"]
  , testCase "shard names" $ do
      shardNameFor "conf/batch-" "conf/batch-1-loans.yaml" @?= "1-loans"
      shardNameFor "conf/batch" "conf/batch-2.yaml" @?= "2"
      shardNameFor "conf/batch" "conf/batch.yaml" @?= "batch"
      shardNameFor "conf/b" "conf/b a'b.yaml" @?= "a_b"
  , testCase "calls per second" $ do
      let line time calls = "[2026-12-22 15:00:" <> time <> "] [status] tests: 0/1, fuzzing: " <> calls <> "/1000, cov: 5"
      callRate [line "00.00" "100", "noise", line "10.00" "600"] @?= Just 50
      callRate [line "00.00" "100"] @?= Nothing
      callRate [] @?= Nothing
  , testCase "a quoted argument is one word, whatever is in it" $ do
      let word = "a 'b' \"c\" $(echo no) `echo no` \\ ; & * \n-x"
      readProcess "sh" ["-c", "printf %s " <> shellQuote word] "" >>= (@?= word)
  , testCase "handlers that are gone are noticed" $ do
      output <- compileContracts testConfig.solConf ("cluster/breaks.sol" :| [])
      let Contracts contracts = output.contracts
      assertBool "compiled" $ not (Map.null contracts)
      missingHandlers output (Whitelist ["Breaks.check(uint256)", "Checks.note(uint256)"]) @?= []
      missingHandlers output (Whitelist ["Breaks.check(uint8)", "Breaks.late()", "Gone.late()"]) @?= ["Breaks.check(uint8)", "Gone.late()"]
      missingHandlers output (Blacklist ["Gone.late()"]) @?= []
  ]
