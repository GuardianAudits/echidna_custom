module Tests.Launch (launchTests) where

import Data.Aeson (Value(..), decode, encode, object, toJSON, (.=))
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import System.Process (readProcess)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit

import EVM.ABI (AbiValue(..))
import EVM.Solidity (BuildOutput(..), Contracts(..))

import Common (testConfig)
import Echidna.Cluster.Launch
import Echidna.Cluster.Hub.State (LogRecord(..), StoredBreak(..))
import Echidna.Cluster.Launch.MCP (answer, describeBreak)
import Echidna.Cluster.Launch.Scripts (shellQuote)
import Echidna.Cluster.Launch.Sync (missingHandlers)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Cluster (BreakReport(..))
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Solidity (Filter(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))

-- | What needs no hosts. The rest is in tests/cluster/*_test.py.
launchTests :: TestTree
launchTests = testGroup "Cluster launcher"
  [ testCase "pool file" $ do
      parsePool "# all hosts\ncon1 workers=6 mem=9G rts=-M8G,-A16m arenas=2 dir=/data/runs # big\n\nuser@con2\n" @?= Right
        [ PoolHost { host = "con1", workers = Just 6, mem = Just "9G", rts = Just "-M8G -A16m", arenas = Just 2, dir = "/data/runs" }
        , PoolHost { host = "user@con2", workers = Nothing, mem = Nothing, rts = Nothing, arenas = Nothing, dir = "echidna-runs" } ]
      let refused what = assertBool what (isLeft (parsePool what))
      mapM_ refused [ "", "# none", "con1\ncon1", "-oProxyCommand=x", "a;b", "$(x)", "con1 workers=0", "con1 workers=x"
                    , "con1 mem=lots", "con1 cores=3", "con1 rts=;x", "con1 rts=-RTS", "con1 arenas=0", "con1 dir=../x", "con1 dir=-x" ]
  , testCase "which hosts can take a shard" $ do
      let gb n = n * 1024 * 1024
          free = Facts { machine = "m", system = "Linux-x86_64", cores = 6, load = 0.5, memTotal = gb 11, memFree = gb 10
                       , disk = gb 50, lockedBy = Nothing, busyWith = [], missingTools = [] }
          host = PoolHost { host = "a", workers = Nothing, mem = Nothing, rts = Nothing, arenas = Nothing, dir = "d" }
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
  , testCase "an agent gets an answer to each request" $ do
      let ask line = answer (\name _ -> case name of
            "get_status" -> pure (Right "all fine")
            "list_breaks" -> ioError (userError "gone")
            _ -> pure (Left "no such group")) line
          reply line = ask line >>= maybe (assertFailure "no answer") pure
          at path v = foldl (\x key -> x >>= field key) (Just v) path :: Maybe Value
          called name = "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\",\"params\":{\"name\":\"" <> name <> "\"}}"
          content isError text = Just $ object
            ["content" .= [object ["type" .= ("text" :: Text), "text" .= (text :: Text)]], "isError" .= (isError :: Bool)]
      start <- reply "{\"jsonrpc\":\"2.0\",\"id\":\"a\",\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-03-26\"}}"
      at ["id"] start @?= Just "a"
      at ["result", "protocolVersion"] start @?= Just "2025-03-26"
      newer <- reply "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2099-01-01\"}}"
      at ["result", "protocolVersion"] newer @?= Just "2025-06-18"
      ask "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}" >>= (@?= Nothing)
      list <- reply "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}"
      (map (field "name") <$> (field "result" list >>= field "tools") :: Maybe [Maybe Text])
        @?= Just [Just "get_status", Just "list_breaks", Just "get_break"]
      reply (called "get_status") >>= (@?= content False "all fine") . field "result"
      reply (called "get_break") >>= (@?= content True "no such group") . field "result"
      -- a failure is an answer too, and does not end the server
      reply (called "list_breaks") >>= (@?= Just (Bool True)) . at ["result", "isError"]
      reply (called "rm") >>= (@?= Just (toJSON (-32602 :: Int))) . at ["error", "code"]
      reply "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"other\"}" >>= (@?= Just (toJSON (-32601 :: Int))) . at ["error", "code"]
      reply "{" >>= (@?= Just (toJSON (-32700 :: Int))) . at ["error", "code"]
      (decode . encode =<< Just list) @?= Just list
  , testCase "a break for an agent: the minimized sequence, or the full one" $ do
      let call n = Tx { call = SolCall ("set", [AbiUInt 256 n]), src = 0x10000, dst = 1, gas = 1, gasprice = 0, value = 0, delay = (5, 2) }
          break1 = BreakReport { breakId = "b1", handler = "set(uint256)", reason = Just "too big", outcome = "", logs = ["E(1)"], foundAt = 0, foundHow = Nothing, txs = map call [1, 2, 3] }
          stored = [LogBreak { stored = StoredBreak { shard = "s", run = "r", break' = break1 } }]
          shorter n = LogMinimized { breakId = "b1", handler = "set(uint256)", txs = map call n, certificate = Null }
          group extra = object ["breaks" .= [object (["group" .= ("g" :: Text), "hits" .= (4 :: Int), "shortest" .= object ["break" .= ("b1" :: Text)]] <> extra)]]
          withMinimized = group ["minimized" .= object ["break" .= ("b1" :: Text)]]
          calls (Right (_, file, text)) = (takeWhile (/= '/') file, [ l | l <- T.lines text, ". set(" `T.isInfixOf` l ])
          calls (Left why) = (T.unpack why, [])
          line i n = i <> ". set(" <> n <> ") from 0x0000000000000000000000000000000000010000, after 5 s and 2 blocks"
          records = stored <> [shorter [2, 3], shorter [3]]
      calls (describeBreak withMinimized records "g" False) @?= ("minimized", [line "1" "3"])
      calls (describeBreak withMinimized records "g" True) @?= ("reproducers", [line "1" "1", line "2" "2", line "3" "3"])
      calls (describeBreak (group []) stored "g" False) @?= ("reproducers", [line "1" "1", line "2" "2", line "3" "3"])
      assertBool "another group" $ isLeft (describeBreak withMinimized records "h" False)
      assertBool "not stored yet" $ isLeft (describeBreak withMinimized [] "g" False)
  , testCase "handlers that are gone are noticed" $ do
      output <- compileContracts testConfig.solConf ("cluster/breaks.sol" :| [])
      let Contracts contracts = output.contracts
      assertBool "compiled" $ not (Map.null contracts)
      missingHandlers output (Whitelist ["Breaks.check(uint256)", "Checks.note(uint256)"]) @?= []
      missingHandlers output (Whitelist ["Breaks.check(uint8)", "Breaks.late()", "Gone.late()"]) @?= ["Breaks.check(uint8)", "Gone.late()"]
      missingHandlers output (Blacklist ["Gone.late()"]) @?= []
  , testCase "a handler with a struct is found under the filter's name" $ do
      output <- compileContracts testConfig.solConf ("cluster/structs.sol" :| [])
      missingHandlers output (Whitelist ["Structs.order(uint256,(uint256,uint256[]),(bool,address)[])"]) @?= []
      missingHandlers output (Whitelist ["Structs.order(uint256,(uint256,uint256),(bool,address)[])"])
        @?= ["Structs.order(uint256,(uint256,uint256),(bool,address)[])"]
  ]
