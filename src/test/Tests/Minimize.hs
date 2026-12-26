{-# LANGUAGE GADTs #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}

module Tests.Minimize (minimizeTests) where

import Control.Concurrent.MVar (modifyMVar_)
import Control.Exception (SomeException, bracket, evaluate, try)
import Control.Monad (forM_, unless, when)
import Control.Monad.Reader (ReaderT, runReaderT)
import Data.Aeson (decode, encode)
import Data.Bits (setBit, (.&.))
import Data.IORef (mkWeakIORef, newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, nub)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Primitive.PrimArray (primArrayFromList, primArrayToList)
import Network.Socket qualified as Socket
import System.Directory (doesFileExist, removePathForcibly)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performMajorGC)
import System.Mem.Weak (deRefWeak)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertEqual, assertFailure, testCase)
import Test.Tasty.Providers qualified as Tasty
import Test.Tasty.QuickCheck
  (Gen, choose, counterexample, elements, forAll, frequency, ioProperty, property, testProperty, vectorOf, withMaxSuccess, (===))
import Test.Tasty.Runners qualified as Tasty

import EVM.ABI (AbiValue(..))
import EVM.Dapp (DappInfo(..))
import EVM.FeeSchedule (FeeSchedule(..))
import EVM.Fetch qualified as Fetch
import EVM.Solidity (SolcContract(..))
import EVM.Types hiding (BlockNumber, Env, GT, LT, TxValue)
import EVM.Types qualified as EVM

import Common (loadSolTests, solcV, testConfig, withSolcVersion)
import Echidna ()
import Echidna.Exec (execTx)
import Echidna.Evm2 (newEvm2)
import Echidna.Minimize
import Echidna.Minimize.Replay (Outcome(..), TouchedPoints(..), compactVM, coveragePointSet, newQueries, privateEnv, runTarget)
import Echidna.Minimize.State
import Echidna.Onchain (safeFetchContractFrom)
import Echidna.Solidity (compileContracts)
import Echidna.Types (emptyAccount)
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Coverage (coverageStatsExact)
import Echidna.Types.Coverage.Atomic (ptrEq)
import Echidna.Types.Coverage.PointId
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), basicTx)

-- * Setup

-- | Compiled and deployed once for all tests. Replays never change it, which
-- "leaves the campaign alone" checks.
{-# NOINLINE setup #-}
setup :: (VM Concrete, Env)
setup = unsafePerformIO $ do
  let cfg = testConfig { solConf = testConfig.solConf { allowFFI = True, balanceContract = 1000, disableSlither = True, testMode = "assertion" } }
  build <- compileContracts cfg.solConf ("minimize/minimize.sol" :| [])
  (vm, env, _) <- loadSolTests cfg build (Just "MinimizeTarget")
  pure (vm, env)

vm0 :: VM Concrete
vm0 = fst setup

env0 :: Env
env0 = snd setup

harness, user :: Addr
harness = env0.cfg.solConf.contractAddr
user = 0x10000

call :: Text -> [AbiValue] -> Tx
call f args = basicTx f args user harness 100_000_000 (0, 0)

uint :: Integer -> AbiValue
uint = AbiUInt 256 . fromInteger

waiting :: (W256, W256) -> Tx -> Tx
waiting d tx = tx { delay = d }

onlyWait :: Tx -> Tx
onlyWait tx = tx { call = NoCall }

run :: ReaderT Env IO a -> IO a
run act = runReaderT act env0

names :: [Tx] -> [Text]
names txs = [ case tx.call of { SolCall (f, _) -> f; NoCall -> "*wait*"; _ -> "?" } | tx <- txs ]

test :: String -> Assertion -> TestTree
test name = needsSolc name . testCase name

needsSolc :: String -> TestTree -> TestTree
needsSolc name t = if haveSolc then t else Tasty.singleTest name (Skipped "needs solc 0.8.25 or later")

-- | Tasty only knows passed and failed. This one counts as passed, but its line
-- says SKIPPED and why, not OK.
newtype Skipped = Skipped String

instance Tasty.IsTest Skipped where
  run _ (Skipped why) _ = pure (Tasty.testPassed why) { Tasty.resultShortDescription = "SKIPPED" }
  testOptions = pure []

-- | True as well if solc cannot be run at all: the tests then fail and show it.
{-# NOINLINE haveSolc #-}
haveSolc :: Bool
haveSolc = unsafePerformIO $ do
  ref <- newIORef False
  try (withSolcVersion (Just (>= solcV (0,8,25))) (writeIORef ref True)) >>= \case
    Left (_ :: SomeException) -> pure True
    Right () -> readIORef ref

minimizeIn :: Env -> Criterion -> [Tx] -> IO MinimizeOutcome
minimizeIn env criterion txs = runReaderT (minimizeSequenceWith criterion 5000 vm0 txs (length txs - 1)) env

minimizesTo :: Criterion -> [Tx] -> [Text] -> Assertion
minimizesTo criterion txs expected = do
  outcome <- minimizeIn env0 criterion txs
  case outcome of
    Minimized short cert -> do
      assertEqual "remaining calls" expected (names short)
      assertBool "is minimal" cert.onlyMinimal
      assertEqual "criterion" criterion cert.criterion
      assertEqual "certificate survives JSON" (Just cert) (decode (encode cert))
      again <- run $ verifyMinimizedWith criterion vm0 txs (length txs - 1) short
      case again of
        Left why -> assertFailure ("independent check: " <> T.unpack why)
        Right c -> assertEqual "same evidence" (evidence cert) (evidence c)
    other -> assertFailure (show other)
  where
  evidence c = (c.initialStateHash, c.preStateHash, c.postStateHash, c.resultHash, c.logsHash, c.coverageHash, c.preStateDiff)

-- | The checker rejects this shorter sequence, for this reason.
rejects :: Criterion -> [Tx] -> [Tx] -> String -> Assertion
rejects criterion full short why =
  run (verifyMinimizedWith criterion vm0 full (length full - 1) short) >>= saying why

saying :: String -> Either Text a -> Assertion
saying why = \case
  Right _ -> assertFailure "was accepted"
  Left reason -> assertBool (T.unpack reason) (why `isInfixOf` T.unpack reason)

accepted :: Either Text a -> Assertion
accepted = either (assertFailure . T.unpack) (const $ pure ())

failsWith :: String -> MinimizeOutcome -> Assertion
failsWith why = \case
  MinimizeFailed reason -> saying why (Left reason :: Either Text ())
  other -> assertFailure (show other)

-- | The address of a contract that "bomb" as the first call creates and destroys
destroyed :: IO Addr
destroyed = do
  (_, vm1) <- run $ execTx vm0 (call "bomb" [])
  case vm1.tx.subState.selfdestructs of
    LitAddr d : _ -> pure d
    _ -> assertFailure "nothing was destroyed"

-- * Tests

minimizeTests :: TestTree
minimizeTests = testGroup "Sequence minimizer"
  [ removalTests, rejectionTests, outcomeTests, stateTests, mutationTests, forkTests, memoryTests, refusalTests, propertyTests ]

junk :: [Tx]
junk =
  [ call "noop" [], call "look" [], call "failing" [uint 3], call "setC" [uint 5]
  , call "incC" [], call "decC" [], call "say" [uint 1], call "temporary" [uint 4], call "setC" [uint 0] ]

setA, setB :: Integer -> Tx
setA x = call "setA" [uint x]
setB x = call "setB" [uint x]

both' :: (Criterion -> Assertion) -> Assertion
both' = forM_ [TargetResult, StrictState]

removalTests :: TestTree
removalTests = testGroup "Removes what the target does not need"
  [ test "junk of every kind" $ both' $ \c ->
      minimizesTo c (junk ++ [setA 7] ++ junk ++ [setB 9] ++ junk ++ [call "both" []]) ["setA", "setB", "both"]
  , test "a write the target never reads: only equal state keeps it" $ do
      let txs = [call "count" [], setA 7, call "value" []]
      minimizesTo StrictState txs ["count", "setA", "value"]
      minimizesTo TargetResult txs ["setA", "value"]
  , test "an overwritten write" $ both' $ \c ->
      minimizesTo c [setA 1, setA 7, call "value" []] ["setA", "value"]
  , test "a pair that cancels out" $ both' $ \c ->
      minimizesTo c [setA 7, call "incC" [], setB 9, call "decC" [], call "both" []] ["setA", "setB", "both"]
  , test "an overwritten write that was read in between stays" $ both' $ \c ->
      minimizesTo c [setA 7, call "copyAtoB" [], setA 1, call "look" [], call "look" []]
        (if c == StrictState then ["setA", "copyAtoB", "setA", "look"] else ["setA", "copyAtoB", "setA", "look"])
  , test "a later call takes over the work" $ both' $ \c ->
      minimizesTo c [call "ensure" [], call "noop" [], call "ensure" [], call "counted" []] ["ensure", "counted"]
  , test "only the delays of calls matter" $ both' $ \c ->
      minimizesTo c [waiting (60, 1) (call "failing" [uint 1]), waiting (50, 2) (call "noop" []), call "late" []] ["*wait*", "late"]
  , test "block number from a delay" $
      minimizesTo TargetResult [waiting (60, 3) (call "say" [uint 1]), call "blockNumber" []] ["*wait*", "blockNumber"]
  , test "warp sets the time, whatever the delay before it" $
      both' $ \c -> minimizesTo c [call "noop" [], call "warp" [uint 1600000000], call "late" []] ["warp", "late"]
  , test "contract creation counts through the nonce" $ do
      let txs = [call "make" [uint 1], call "forgetChild" [], call "noop" [], call "creates" []]
      minimizesTo TargetResult txs ["make", "creates"]
      minimizesTo StrictState txs ["make", "forgetChild", "creates"]
  , test "sent ether" $
      minimizesTo TargetResult [call "pay" [AbiAddress 0xaaaa, uint 10], call "count" [], call "balance" []] ["pay", "balance"]
  , test "transient storage does not outlive a call" $ both' $ \c ->
      minimizesTo c [call "temporary" [uint 3], call "readTemporary" []] ["readTemporary"]
  , test "a prank does not outlive a call" $ both' $ \c ->
      minimizesTo c [call "leavePrank" [], call "askSelf" []] ["askSelf"]
  , test "cheatcode environment" $
      minimizesTo TargetResult [call "setX" [AbiString "5"], call "count" [], call "readX" []] ["setX", "readX"]
  , test "a reverting target" $
      minimizesTo TargetResult [setA 7, call "count" [], call "reverts" []] ["setA", "reverts"]
  , test "a failed assertion" $
      minimizesTo TargetResult [call "count" [], setA 7, setB 7, call "asserts" []] ["setA", "asserts"]
  , test "a failed assertion with its reason in an event" $
      minimizesTo TargetResult [call "count" [], setA 7, setB 7, call "breaks" []] ["setA", "breaks"]
  , test "what an earlier call destroyed, if the target reverts" $ do
      let txs = [setA 7, call "bomb" [], call "reverts" []]
      minimizesTo TargetResult txs ["setA", "reverts"]
      minimizesTo StrictState txs ["setA", "bomb", "reverts"]
  , test "the final check decides, not the search" $ do
      -- The search drops the failing calls, which changed no state. But the target
      -- goes to a destroyed contract and is skipped, so what the checks read
      -- after it is still the result of the call before it.
      dead <- destroyed
      let toDead = (call "noop" []) { dst = dead }
          txs = [call "bomb" [], call "failing" [uint 1], call "failing" [uint 2], toDead]
      minimizeIn env0 TargetResult txs >>= \case
        Minimized short _ -> run (verifyMinimized vm0 txs 3 short) >>= accepted
        other -> assertFailure (show other)
  , test "a call to a destroyed contract does not move time" $ do
      dead <- destroyed
      let toDead = waiting (100, 1) (call "noop" []) { dst = dead }
          txs = [call "bomb" [], toDead, call "late" []]
      minimizesTo StrictState txs ["bomb", "late"]
      -- waiting there instead would be wrong
      let wrong = [call "bomb" [], onlyWait (waiting (100, 1) (call "noop" [])), call "late" []]
      rejects StrictState txs wrong "BlockTimestamp"
      rejects TargetResult txs wrong "CallLog #0"
  , test "calls after the target are ignored" $
      run (minimizeSequence 1000 vm0 [call "count" [], setA 7, call "value" [], setA 1] 2) >>= \case
        Minimized short _ -> assertEqual "calls" ["setA", "value"] (names short)
        other -> assertFailure (show other)
  , test "joined waits stay within what the campaign generates" $ do
      let wait = waiting (400_000, 40_000) (call "noop" [])
      both' $ \c -> minimizeIn env0 c [wait, wait, wait, call "blockNumber" []] >>= \case
        Minimized short _ ->
          assertEqual "waits" [(604_800, 60_480), (595_200, 59_520), (0, 0)] [ tx.delay | tx <- short ]
        other -> assertFailure (show other)
  , test "waits the target does not need, but not for equal state" $ do
      let txs = [waiting (30, 1) (call "noop" []), waiting (5, 1) (setA 7), waiting (20, 2) (call "noop" []), call "value" []]
      minimizesTo StrictState txs ["*wait*", "setA", "*wait*", "value"]
      minimizesTo TargetResult txs ["setA", "value"]
      minimizeIn env0 TargetResult txs >>= \case
        Minimized short cert -> do
          assertEqual "the kept call's own delay" [(5, 1), (0, 0)] [ tx.delay | tx <- short ]
          assertEqual "time" ((55, 4), (5, 1)) (cert.fullWait, cert.minimizedWait)
          assertBool "says so" ("5 of 55 seconds and 1 of 4 blocks" `T.isInfixOf` cert.statement)
        other -> assertFailure (show other)
  , test "only the waits the target needs stay, where they were" $ do
      let env = env0 { cfg = env0.cfg { txConf = env0.cfg.txConf { maxTimeDelay = 60, maxBlockDelay = 60 } } }
          wait = waiting (60, 1) (call "noop" [])
      minimizeIn env TargetResult [wait, setB 9, wait, wait, setA 7, wait, call "late" []] >>= \case
        Minimized short cert -> do
          assertEqual "calls" ["*wait*", "*wait*", "late"] (names short)
          assertBool "minimal" cert.onlyMinimal
        other -> assertFailure (show other)
  , test "a call that only undoes its own delay" $ do
      let now = case vm0.block.timestamp of { Lit t -> toInteger t; _ -> 0 }
      minimizesTo TargetResult [setA 7, waiting (100, 1) (call "warp" [uint now]), call "valueAndTime" []] ["setA", "valueAndTime"]
  , test "calls that can only go one after the other" $ both' $ \c ->
      -- cleanC is needed because of setC, and cleanCounter because of cleanC
      minimizesTo c [call "setC" [uint 1], setA 7, call "cleanC" [], setB 9, call "cleanCounter" [], call "make" [uint 1], call "clean" []]
        ["setA", "setB", "make", "clean"]
  , test "a wait that can only go once a later call is gone" $ do
      -- settle needs the first wait, and is itself only needed because of setC
      let txs = [call "setC" [uint 1], waiting (50, 1) (call "noop" []), waiting (200, 1) (call "settle" [uint 225]), setA 7, call "finish" [uint 150]]
      minimizesTo TargetResult txs ["*wait*", "setA", "finish"]
      minimizeIn env0 TargetResult txs >>= \case
        Minimized short _ -> assertEqual "waits" [(200, 1), (0, 0), (0, 0)] [ tx.delay | tx <- short ]
        other -> assertFailure (show other)
  , test "two waits that can only go together, once a later call is gone" $
      minimizesTo TargetResult
        [call "setC" [uint 1], waiting (100, 1) (call "noop" []), waiting (100, 1) (call "settle" [uint 150]), setA 7, call "finish" [uint 0]]
        ["setA", "finish"]
  , test "a call that is needed keeps the waits around it apart" $ do
      -- the warp undoes the first wait, so only the second one counts
      let wait = waiting (60, 1) (call "noop" [])
      minimizesTo TargetResult [wait, wait, call "warp" [uint 1], waiting (100, 1) (call "noop" []), call "blockTime" []]
        ["warp", "*wait*", "blockTime"]
  , test "a small budget still gives a proven result" $ do
      let txs = junk ++ [call "count" [], setA 7, setB 9, call "both" []]
          minimize n = run (minimizeSequence n vm0 txs (length txs - 1))
      minimize (4 * length txs) >>= \case
        Minimized short cert -> do
          assertBool "not claimed minimal" (not cert.onlyMinimal || names short == ["setA", "setB", "both"])
          assertBool "within budget" (cert.replayedCalls <= 4 * length txs)
          assertBool "shorter" (length short < length txs)
        other -> assertFailure (show other)
      minimize (4 * length txs - 1) >>= failsWith "budget"
  ]

-- | End to end: the shorter sequence is wrong, and the checker says why.
rejectionTests :: TestTree
rejectionTests = testGroup "The checker rejects a wrong sequence"
  [ test "a dropped call: log missing" $ bothWays [setA 7, setB 9, call "both" []] [setB 9, call "both" []] "CallLog #0"
  , test "different log data" $ bothWays [setA 7, call "logs" []] [call "logs" []] "CallLog #0"
  , test "different log topic" $ bothWays [setA 7, call "topic" []] [call "topic" []] "CallLog #0"
  , test "different log of a failed assertion, all else equal" $
      bothWays [setA 7, call "breaks" []] [call "breaks" []] "CallLog #0"
  , test "different log of a call that reverted inside a successful target" $
      bothWays [setA 7, call "innerRevert" []] [call "innerRevert" []] "CallLog #0"
  , test "different return data" $ bothWays [setA 7, call "value" []] [call "value" []] "CallResult"
  , test "different revert data" $ bothWays [setA 7, call "reverts" []] [call "reverts" []] "CallResult"
  , test "different result kind" $ do
      bothWays [setA 7, call "kind" []] [call "kind" []] "CallResult"
      bothWays [setA 7, call "asserts" []] [call "asserts" []] "CallResult"
  , test "different coverage only" $ bothWays [setA 7, call "branch" []] [call "branch" []] "CallCoverage"
  , test "a dropped delay" $ do
      let full = [waiting (100, 1) (call "noop" []), call "late" []]
      rejects TargetResult full [call "late" []] "CallLog #0"
      rejects StrictState full [call "late" []] "BlockTimestamp"
  , testGroup "waits that were not removed there, though the target does not care" $
      let
        full = [waiting (30, 1) (call "noop" []), setA 7, waiting (20, 2) (call "noop" []), call "value" []]
        wait d = onlyWait (waiting d (call "noop" []))
        no name short why = test name $ rejects TargetResult full short why
        elsewhere = "waits longer or elsewhere"
      in
      [ no "more time than was removed" [wait (31, 1), setA 7, call "value" []] elsewhere
      , no "more blocks but not more time" [setA 7, wait (20, 3), call "value" []] elsewhere
      , no "more time but not more blocks" [setA 7, wait (21, 2), call "value" []] elsewhere
      , no "more in several waits" [wait (20, 0), wait (20, 0), setA 7, call "value" []] elsewhere
      , no "the right total at the wrong place" [wait (50, 3), setA 7, call "value" []] elsewhere
      , no "moved behind the call" [setA 7, wait (30, 1), wait (20, 2), call "value" []] elsewhere
      , test "above the limit of the campaign" $ do
          let long = replicate 2 (waiting (400_000, 1) (call "noop" [])) ++ [call "value" []]
          rejects TargetResult long [wait (800_000, 2), call "value" []] "longer than the campaign generates"
          let blocks = replicate 2 (waiting (1, 40_000) (call "noop" [])) ++ [call "value" []]
          rejects TargetResult blocks [wait (2, 80_000), call "value" []] "longer than the campaign generates"
      , test "less is fine for an equal outcome only" $ do
          let ok short = run (verifyMinimized vm0 full 3 short) >>= accepted
          ok [setA 7, call "value" []]
          ok [wait (30, 1), setA 7, wait (10, 1), wait (10, 1), call "value" []]
          ok [wait (30, 0), setA 7, wait (0, 2), call "value" []]
          rejects StrictState full [wait (30, 1), setA 7, wait (20, 1), call "value" []] "BlockNumber"
      , test "a repeated call: either may be the one that stayed" $ do
          let twice = [setA 7, waiting (5, 5) (call "noop" []), setA 7, call "value" []]
          run (verifyMinimized vm0 twice 3 [setA 7, wait (5, 5), call "value" []]) >>= accepted
          run (verifyMinimized vm0 twice 3 [wait (5, 5), setA 7, call "value" []]) >>= accepted
          rejects TargetResult twice [setA 7, wait (5, 5), setA 7, wait (1, 1), call "value" []] elsewhere
      , test "a call that was skipped did not wait" $ do
          dead <- destroyed
          let toDead = waiting (9, 9) (call "noop" []) { dst = dead }
          rejects TargetResult [call "bomb" [], toDead, setA 7, call "value" []] [wait (9, 9), setA 7, call "value" []] elsewhere
      ]
  , test "a leftover environment variable" $ do
      let full = [call "setX" [AbiString "5"], call "setX" [AbiString "6"], call "readX" []]
          short = [call "setX" [AbiString "5"], call "readX" []]
      rejects TargetResult full short "CallResult"
      rejects StrictState full short "VmOsEnv"
  , test "a dropped contract creation" $ bothWays [call "make" [uint 1], call "creates" []] [call "creates" []] "CallLog #0"
  , test "sent ether" $ bothWays [call "pay" [AbiAddress 0xaaaa, uint 1], call "balance" []] [call "balance" []] "CallResult"
  , test "state the target does not read" $ do
      let drops f why = rejects StrictState [f, call "noop" []] [call "noop" []] why
      drops (call "count" []) "AccStorage slot 0x3"
      drops (call "make" [uint 1]) "contract"
      drops (call "pay" [AbiAddress 0xaaaa, uint 1]) "contract 0x000000000000000000000000000000000000aaaa"
      drops (call "name" []) "VmLabels"
      drops (call "openFork" []) "fork 1"
      drops (call "bomb" []) "TxSelfdestructs"
      -- the target's outcome is the same all the same, and the certificate
      -- says what is not
      run (verifyMinimized vm0 [call "count" [], call "noop" []] 1 [call "noop" []]) >>= \case
        Left why -> assertFailure (T.unpack why)
        Right cert -> do
          assertEqual "harness slots listed" 1 cert.preStateDiff.harnessSlots
          assertEqual "nothing else" (0, 0, 0) (cert.preStateDiff.otherSlots, cert.preStateDiff.otherContracts, cert.preStateDiff.otherFields)
          assertBool "says so" ("does not mean equal behaviour" `T.isInfixOf` cert.statement)
  , test "different self-destructed contract only" $
      bothWays [call "make" [uint 1], call "bomb" []] [call "bomb" []] "CallObserved"
  , testGroup "a changed detail, though the target does the same" $ concat
      [ [ test (name <> " of a kept call") $
            rejects TargetResult unchanged [change (call "noop" []), call "look" []] "is not the full one with calls removed"
        , test (name <> " of the target") $
            rejects TargetResult unchanged [call "noop" [], change (call "look" [])] "does not end with the target call" ]
      | let unchanged = [call "noop" [], call "look" []]
      , (name, change) <-
          [ ("sender", \tx -> tx { src = 0x20000 }), ("value", \tx -> tx { value = 1 }), ("gas", \tx -> tx { gas = tx.gas - 1 })
          , ("gas price", \tx -> tx { gasprice = tx.gasprice + 1 }), ("delay", waiting (1, 1)) ] :: [(String, Tx -> Tx)] ]
  , test "a different target" $ rejects TargetResult [setA 7, call "both" []] [setA 7, call "noop" []] "does not end with the target"
  , test "a changed argument" $ rejects TargetResult [setA 7, call "noop" []] [setA 8, call "noop" []] "is not the full one with calls removed"
  , test "a changed order" $ rejects TargetResult [setA 7, setB 1, call "noop" []] [setB 1, setA 7, call "noop" []] "is not the full one with calls removed"
  , test "a repeated call" $ rejects TargetResult [setA 7, call "noop" []] [setA 7, setA 7, call "noop" []] "is not the full one with calls removed"
  , test "a call from elsewhere" $ rejects TargetResult [setA 7, call "noop" []] [call "look" [], call "noop" []] "is not the full one with calls removed"
  ]
  where
  bothWays full short why = do
    rejects TargetResult full short why
    rejects StrictState full short "state before the target"

-- * Faults injected into what the target did

probe :: Tx
probe = call "probe" []

{-# NOINLINE probed #-}
probed :: Outcome
probed = unsafePerformIO $ do
  env <- privateEnv env0
  qs <- newQueries
  (_, before) <- run $ execTx vm0 (setA 7)
  runTarget env qs before probe

type OutcomeFault = (Field, String, Outcome -> Outcome)

outcomeFaults :: [OutcomeFault]
outcomeFaults =
  [ (CallResult, "revert instead of success, same data", withResult failed)
  , (CallResult, "other return data", withResult (const $ VMSuccess (ConcreteBuf "x")))
  , (CallResult, "other failure", withResult (const $ VMFailure StackLimitExceeded))
  , (CallLog, "log dropped", withLogs (drop 1))
  , (CallLog, "log added", withLogs (\ls -> take 1 ls ++ ls))
  , (CallLog, "log order", withLogs reverse)
  , (CallLog, "log data", withLogs (map (\case { LogEntry a _ t -> LogEntry a (ConcreteBuf "x") t; l -> l })))
  , (CallLog, "log address", withLogs (map (\case { LogEntry _ d t -> LogEntry (Lit 1) d t; l -> l })))
  , (CallLog, "log topic", withLogs (map (\case { LogEntry a d _ -> LogEntry a d [Lit 5]; l -> l })))
  , (CallLog, "log topic dropped", withLogs (map (\case { LogEntry a d t -> LogEntry a d (drop 1 t); l -> l })))
  , (CallObserved, "stale result", withVM (\v -> v { result = Nothing }))
  , (CallObserved, "calldata", withVM (\v -> v { state = v.state { calldata = mempty } }))
  , (CallObserved, "call value", withVM (\v -> v { state = v.state { callvalue = Lit 1 } }))
  , (CallObserved, "code contract", withVM (\v -> v { state = v.state { codeContract = LitAddr 1 } }))
  , (CallObserved, "self-destructed contract", withVM (\v -> v { tx = v.tx { subState = v.tx.subState { selfdestructs = [LitAddr 1] } } }))
  , (CallCoverage, "a point less", withWord (\w -> w .&. (w - 1)))
  , (CallCoverage, "a point more", withWord (`setBit` 62))
  ]
  where
  failed = \case { VMSuccess b -> VMFailure (Revert b); r -> r }
  withResult f (Outcome r l v c g) = Outcome (f r) l v c g
  withLogs f (Outcome r l v c g) = Outcome r (f l) v c g
  withVM f (Outcome r l v c g) = Outcome r l (f v) c g
  -- the first word with a point in it
  withWord f (Outcome r l v (TouchedPoints units) g) =
    let change (bits, edges) =
          let ws = primArrayToList bits
              (zeros, rest) = span (== 0) ws
          in (primArrayFromList (zeros ++ [ f w | w <- take 1 rest ] ++ drop 1 rest), edges)
    in Outcome r l v (TouchedPoints (Map.adjust change (fst (Map.findMin units)) units)) g

outcomeTests :: TestTree
outcomeTests = testGroup "The checker sees every part of the outcome"
  [ test (show f <> ": " <> name) $ do
      assertEqual "unchanged" (Right ()) (compareOutcomes noMask ("full", probed) ("minimized", probed))
      saying (show f) (compareOutcomes noMask ("full", probed) ("minimized", fault probed))
  | (f, name, fault) <- outcomeFaults ]

-- * Faults injected into the state

type StateFault = (Field, String, VM Concrete -> VM Concrete)

onBlock :: (Block -> Block) -> VM Concrete -> VM Concrete
onBlock f v = v { block = f v.block }

onEnv :: (EVM.Env -> EVM.Env) -> VM Concrete -> VM Concrete
onEnv f v = v { env = f v.env }

onTx :: (TxState -> TxState) -> VM Concrete -> VM Concrete
onTx f v = v { tx = f v.tx }

onConfig :: (RuntimeConfig -> RuntimeConfig) -> VM Concrete -> VM Concrete
onConfig f v = v { config = f v.config }

onState :: (FrameState Concrete -> FrameState Concrete) -> VM Concrete -> VM Concrete
onState f v = v { state = f v.state }

onForks :: (ForkState -> ForkState) -> VM Concrete -> VM Concrete
onForks f v = v { forks = fmap f v.forks }

onAccount :: Addr -> (Contract -> Contract) -> VM Concrete -> VM Concrete
onAccount a f = onEnv $ \e -> e { contracts = Map.adjust f (LitAddr a) e.contracts }

putAccount :: Addr -> Contract -> VM Concrete -> VM Concrete
putAccount a c = onEnv $ \e -> e { contracts = Map.insert (LitAddr a) c e.contracts }

onSlots :: Addr -> (Map.Map W256 W256 -> Map.Map W256 W256) -> VM Concrete -> VM Concrete
onSlots a f = onAccount a $ \c -> c { storage = case c.storage of { ConcreteStore m -> ConcreteStore (f m); s -> s } }

stateFaults :: [StateFault]
stateFaults =
  [ (BlockCoinbase, "coinbase", onBlock $ \b -> b { coinbase = LitAddr 5 })
  , (BlockTimestamp, "timestamp", onBlock $ \b -> b { timestamp = Lit 5 })
  , (BlockNumber, "number", onBlock $ \b -> b { number = Lit 5 })
  , (BlockPrevRandao, "prevrandao", onBlock $ \b -> b { prevRandao = 5 })
  , (BlockGasLimit, "gas limit", onBlock $ \b -> b { gaslimit = 5 })
  , (BlockBaseFee, "base fee", onBlock $ \b -> b { baseFee = 5 })
  , (BlockMaxCodeSize, "max code size", onBlock $ \b -> b { maxCodeSize = 5 })
  , (BlockSchedule, "fee schedule", onBlock $ \b -> b { schedule = b.schedule { g_sload = 1 } })
  , (EnvChainId, "chain id", onEnv $ \e -> e { chainId = 5 })
  , (EnvFreshAddresses, "fresh addresses", onEnv $ \e -> e { freshAddresses = 5 })
  , (EnvFreshGasVals, "fresh gas values", onEnv $ \e -> e { freshGasVals = 5 })
  , (TxGasLimit, "gas limit of the transaction", onTx $ \t -> t { gaslimit = 5 })
  , (TxPriorityFee, "priority fee", onTx $ \t -> t { priorityFee = 5 })
  , (TxToAddr, "to", onTx $ \t -> t { toAddr = LitAddr 5 })
  , (TxValue, "value", onTx $ \t -> t { value = Lit 5 })
  , (TxIsCreate, "creation", onTx $ \t -> t { isCreate = True })
  , (TxFloorGas, "floor gas", onTx $ \t -> t { txdataFloorGas = 5 })
  , (TxSelfdestructs, "self-destructed contract", onTx $ \t -> t { subState = t.subState { selfdestructs = [LitAddr harness] } })
  , (VmAllowFFI, "FFI", onConfig $ \c -> c { allowFFI = not c.allowFFI })
  , (VmBaseState, "base state", onConfig $ \c -> c { baseState = AbstractBase })
  , (VmFreshVar, "fresh variables", \v -> v { freshVar = 5 })
  , (VmExploreDepth, "explore depth", \v -> v { exploreDepth = 5 })
  , (VmMergeState, "merge state", \v -> v { mergeState = MergeState True 1 })
  , (VmLabels, "label", \v -> v { labels = Map.singleton 1 "x" })
  , (VmOsEnv, "environment variable", \v -> v { osEnv = Map.singleton "A" "B" })
  , (VmExpectedRevert, "expected revert", \v -> v { expectedRevert = Just (ExpectedRevert Nothing 1 False Nothing Nothing) })
  , (VmCurrentFork, "active fork", \v -> v { currentFork = 1 })
  , (VmForkUrl, "fork url", onForks $ \f -> f { urlOrAlias = "x" })
  , (AccCode, "code", onAccount harness $ \c -> c { code = RuntimeCode (ConcreteRuntimeCode "\0") })
  , (AccNonce, "nonce", onAccount harness $ \c -> c { nonce = fmap (+ 1) c.nonce })
  , (AccBalance, "balance", onAccount harness $ \c -> c { balance = Lit 1 })
  , (AccExternal, "external", onAccount harness $ \c -> c { external = True })
  , (AccCollides, "touched slot of an account without nonce and code", onSlots user (Map.insert 1 0))
  , (AccStorage, "one slot", onSlots harness (Map.insert 0 99))
  , (AccStorage, "one slot lost", onSlots harness (Map.delete 4))
  , (AccTStorage, "transient slot", onAccount harness $ \c -> c { tStorage = ConcreteStore (Map.singleton 0 1) })
  ]

sameStates :: Mask -> Baseline -> VM Concrete -> VM Concrete -> Either Text ()
sameStates mask base a b = compareStates mask base "state" ("full", a) ("minimized", b)

stateTests :: TestTree
stateTests = testGroup "The checker sees every part of the state" $
  [ test (show f <> ": " <> name) $ do
      assertEqual "unchanged" (Right ()) (sameStates noMask NoFork vm0 vm0)
      saying (show f) (sameStates noMask NoFork vm0 (fault vm0))
      -- the canonical bytes, which the hashes are of, differ as well
      assertBool "same bytes" (bytes vm0 /= bytes (fault vm0))
  | (f, name, fault) <- stateFaults ] ++
  [ test "entries are sorted, so the comparison cannot skip one" $ do
      (_, vm1) <- run $ execTx vm0 (call "openFork" [])
      let ks = map fst (canonicalState NoFork vm1)
      assertBool "strictly ascending" (and (zipWith (<) ks (drop 1 ks)))
  , test "a difference inside another fork" $ do
      (_, vm1) <- run $ execTx vm0 (call "openFork" [])
      saying "fork 1 contract" $ sameStates noMask NoFork vm1 $
        onForks (\f -> f { env = f.env { contracts = Map.delete (LitAddr harness) f.env.contracts } }) vm1
  , test "off a fork, a zero slot is an absent slot" $
      assertEqual "equal" (Right ()) (sameStates noMask NoFork vm0 (onSlots harness (Map.insert 77 0) vm0))
  , test "symbolic values are never equal" $ do
      let v = onBlock (\b -> b { timestamp = Var "t" }) vm0
      saying "BlockTimestamp" (sameStates noMask NoFork v v)
      assertEqual "no bytes" Nothing (bytes v)
      run (initialStateHash v) >>= saying "not concrete"
  , test "what is left out does not influence the next call" $ do
      env <- privateEnv env0
      qs <- newQueries
      expected <- runTarget env qs vm0 probe
      forM_ leftOut $ \(name, change) -> do
        let v = change vm0
        assertEqual (name <> " is left out") (Right ()) (sameStates noMask NoFork vm0 v)
        got <- runTarget env qs v probe
        assertEqual (name <> ": outcome") (Right ()) (compareOutcomes noMask ("clean", expected) ("changed", got))
        assertEqual (name <> ": state after") (Right ()) (sameStates noMask NoFork expected.after got.after)
        assertEqual (name <> ": gas") expected.gasBurned got.gasBurned
  , test "same state as the uninstrumented execution" $ do
      env <- privateEnv env0
      qs <- newQueries
      let go _ [] = pure ()
          go vm (t : ts) = do
            (r, plain) <- run $ execTx vm t
            covered <- runTarget env qs vm t
            assertEqual "result" (show r) (show covered.result)
            assertEqual "state" (Right ()) (sameStates noMask NoFork plain covered.after)
            unless ("VMFailure" `isInfixOf` show r) $ assertEqual "logs" (show (reverse plain.logs)) (show covered.logs)
            go plain ts
      go vm0 (junk ++ [call "make" [uint 1], call "pay" [AbiAddress 0xaaaa, uint 1], call "bomb" [], setA 7, probe, call "breaks" []])
  ]
  where bytes = serialize . canonicalState NoFork

-- | Fields the comparison ignores, each with a value that would matter if
-- anything still read it.
leftOut :: [(String, VM Concrete -> VM Concrete)]
leftOut =
  [ ("result", \v -> v { result = Just (VMFailure StackUnderrun) })
  , ("prank", onState $ \s -> s { overrideCaller = Just (LitAddr 0xbeef) })
  , ("prank for one call", onState $ \s -> s { overrideCaller = Just (LitAddr 0xbeef), resetCaller = True })
  , ("static flag", onState $ \s -> s { static = True })
  , ("stack", onState $ \s -> s { stack = replicate 1024 (Lit 1) })
  , ("pc and code", onState $ \s -> s { pc = 7, code = RuntimeCode (ConcreteRuntimeCode "\0") })
  , ("memory", onState $ \s -> s { memory = SymbolicMemory (ConcreteBuf "x"), memorySize = 1 })
  , ("return data", onState $ \s -> s { returndata = ConcreteBuf "x" })
  , ("gas left", onState $ \s -> s { gas = 1 })
  , ("logs", \v -> v { logs = [LogEntry (Lit 1) mempty []] })
  , ("burned", \v -> v { burned = v.burned + 12345 })
  , ("gas price", onTx $ \t -> t { gasprice = 5 })
  , ("origin", onTx $ \t -> t { origin = LitAddr 5 })
  , ("recording", onTx $ \t -> t { recordingStorageAccesses = True, recordedStorageReads = [(LitAddr harness, 0)], recordedStorageWrites = [(LitAddr harness, 0)] })
  , ("reversion state", onTx $ \t -> t { txReversion = mempty })
  , ("warm slots and refunds", onTx $ \t -> t { subState = t.subState
      { accessedStorageKeys = Set.singleton (LitAddr harness, 0), accessedAddresses = Set.singleton (LitAddr 5)
      , refunds = [(LitAddr harness, 1000)], touchedAccounts = [LitAddr harness], createdContracts = Set.singleton (LitAddr harness) } })
  , ("traces on", onConfig $ \c -> c { traceEnabled = not c.traceEnabled })
  , ("visited paths", \v -> v { pathsVisited = Map.singleton ((LitAddr harness, 0), 0) True })
  , ("iterations", \v -> v { iterations = Map.singleton (LitAddr harness, 0) (3, []) })
  , ("constraints", \v -> v { constraints = [PBool False] })
  , ("visited paths of forks", onForks $ \f -> f { pathsVisited = Map.singleton ((LitAddr harness, 0), 0) True })
  ]

-- * Mutation tests of the comparison

-- | Every compared field has a fault that nothing else catches: with the field
-- taken out of the comparison, a test above would fail.
mutationTests :: TestTree
mutationTests = testGroup "Taking a field out of the comparison is noticed" $
  [ test (show f) $ do
      let
        outcomes = [ fault | (g, _, fault) <- outcomeFaults, g == f ]
        states = [ fault | (g, _, fault) <- stateFaults, g == f ]
        caughtOutcome mask fault = isLeft' (compareOutcomes mask ("", probed) ("", fault probed))
        caughtState mask fault = isLeft' (sameStates mask NoFork vm0 (fault vm0))
      when (null outcomes && null states) $ assertFailure "no test covers this field"
      assertBool "not caught" (all (caughtOutcome noMask) outcomes && all (caughtState noMask) states)
      assertBool "always caught by another field as well" $
        any (not . caughtOutcome (maskFields [f])) outcomes || any (not . caughtState (maskFields [f])) states
  | f <- [minBound .. maxBound] ] ++
  [ test "whole checker, one part of the outcome ignored" $
      -- each of these sequences goes wrong in that part only
      forM_ [ ("value", [CallResult, CallObserved]), ("logs", [CallLog]), ("topic", [CallLog]), ("breaks", [CallLog])
            , ("innerRevert", [CallLog]), ("branch", [CallCoverage]) ] $ \(f, parts) -> do
        let full = [setA 5, setA 7, call f []]
            check mask = checkMinimized mask env0 TargetResult 1 vm0 full 2 [setA 5, call f []]
        check noMask >>= saying (show (minimum parts))
        check (maskFields parts) >>= accepted
  ]
  where isLeft' = either (const True) (const False)

-- * RPC fork

remoteAddr, noCodeAddr :: Addr
remoteAddr = 0xfeed
noCodeAddr = 0xdada

-- | An environment on a fork that never needs the network: everything is in
-- the cache already.
forkEnv :: IO Env
forkEnv = do
  code <- case [ c.runtimeCode | (n, c) <- Map.toList env0.dapp.solcByName, ":Remote" `T.isSuffixOf` n ] of
    c : _ -> pure c
    [] -> assertFailure "Remote not found"
  session <- Fetch.mkSessionWithoutCache
  modifyMVar_ session.sharedCache $ \c -> pure c
    { Fetch.contractCache = Map.singleton remoteAddr (Fetch.RPCContract (ByteStringS code) 1 5)
    , Fetch.slotCache = Map.fromList [((remoteAddr, 0), 7), ((remoteAddr, 1), 8)] }
  modifyMVar_ session.failedContracts $ pure . Set.insert noCodeAddr
  -- the engine remembers what the fork answered
  evm2 <- traverse (const (newEvm2 1)) env0.evm2
  pure env0 { evm2, cfg = env0.cfg { rpcUrl = Just "http://127.0.0.1:9", rpcBlock = Just 1 }, fetchSession = session }

remoteLoaded :: Env -> IO Contract
remoteLoaded env = do
  (cached, _) <- Fetch.getCacheState env.fetchSession
  case Map.lookup remoteAddr cached of
    Just (Just c) -> pure c
    _ -> assertFailure "not cached"

memoryTests :: TestTree
memoryTests = testGroup "memory"
  [ test "a compacted state does not keep the memory of the call before it" $ do
      marker <- newIORef []
      weak <- mkWeakIORef marker (pure ())
      -- alive as long as anything still refers to the stack of the old state
      kept <- newIORef $! (vm0 { state = vm0.state { stack = unsafePerformIO (readIORef marker) } } :: VM Concrete)
      let alive = performMajorGC >> isJust <$> deRefWeak weak
      alive >>= assertBool "the old state keeps its stack"
      old <- readIORef kept
      writeIORef kept $! compactVM old
      alive >>= assertBool "the compacted one does not" . not
      vm <- readIORef kept
      assertEqual "still the same state" vm0.env.chainId vm.env.chainId
  ]

forkTests :: TestTree
forkTests = testGroup "RPC fork"
  [ test "a contract is decoded once, and again when the fork says something else" $ do
      env <- forkEnv
      let fetched = safeFetchContractFrom env.forkContracts env.fetchSession (Fetch.BlockNumber 1) ["http://127.0.0.1:9"] remoteAddr >>= \case
            Fetch.FetchSuccess c _ -> evaluate c
            _ -> assertFailure "not fetched"
      first <- fetched
      second <- fetched
      assertBool "shared" (ptrEq first second)
      modifyMVar_ env.fetchSession.sharedCache $ \c -> pure c
        { Fetch.contractCache = (\r -> r { Fetch.balance = 6 }) <$> c.contractCache }
      changed <- fetched
      assertEqual "the new balance" (Lit 6) changed.balance
      assertEqual "the old one" (Lit 5) first.balance
      assertEqual "the same code" first.code changed.code
  , test "loaded or not makes no difference, zero does" $ do
      env <- forkEnv
      base <- readBaseline env
      cached <- remoteLoaded env
      let
        absent = vm0
        loaded = putAccount remoteAddr cached vm0
        slot s x = onSlots remoteAddr (Map.insert s x) loaded
        same = assertEqual "equal" (Right ())
        cmp = sameStates noMask base
      same (cmp absent loaded)
      same (cmp (slot 0 7) loaded)
      same (cmp absent (slot 0 7))
      saying "AccStorage slot 0x0" (cmp (slot 0 0) loaded)
      saying "AccStorage slot 0x0" (cmp (slot 0 0) absent)
      saying "AccStorage slot 0x0" (cmp (slot 0 0) (slot 0 7))
      -- slot 5 was never fetched, so nothing is known about it
      saying "AccStorage slot 0x5" (cmp (slot 5 0) loaded)
      same (cmp (slot 5 3) (slot 5 3))
      saying "contract" (cmp absent (putAccount remoteAddr cached { balance = Lit 6 } vm0))
      -- an empty account put there without asking the fork
      let touched a = putAccount a emptyAccount vm0
      saying "contract" (cmp absent (touched remoteAddr))
      saying "contract" (cmp loaded (touched remoteAddr))
      same (cmp absent (touched noCodeAddr))
      -- the fork was never asked about this one
      saying "contract" (cmp absent (touched 0xbabe))
      -- a slot missing from a contract that is not external is zero
      same (cmp vm0 (onSlots harness (Map.insert 77 0) vm0))
  , test "minimizes and proves on a fork" $ do
      env <- forkEnv
      let txs = [call "readRemote" [], call "count" [], call "writeRemote" [uint 5], call "readRemote" [], call "remote" []]
      forM_ [(TargetResult, ["writeRemote", "remote"]), (StrictState, ["count", "writeRemote", "remote"])] $ \(c, expected) ->
        minimizeIn env c txs >>= \case
          Minimized short cert -> do
            assertEqual "calls" expected (names short)
            assertEqual "queries" ["FetchContract", "FetchSlot"] cert.queries
            assertEqual "block" (Just 1) cert.forkBlock
          other -> assertFailure (show other)
      runReaderT (verifyMinimized vm0 txs 4 [call "remote" []]) env >>= saying "CallResult"
      -- a slot that is written but never read is listed as a difference
      runReaderT (verifyMinimized vm0 [call "writeRemote" [uint 5], call "noop" []] 1 [call "noop" []]) env >>= \case
        Left why -> assertFailure (T.unpack why)
        Right cert -> assertEqual "known" (1, 0) (cert.preStateDiff.otherSlots, cert.preStateDiff.unsure)
      unasked <- forkEnv
      modifyMVar_ unasked.fetchSession.sharedCache $ \c -> pure c { Fetch.slotCache = mempty }
      runReaderT (verifyMinimized vm0 [call "writeRemote" [uint 5], call "noop" []] 1 [call "noop" []]) unasked >>= \case
        Left why -> assertFailure (T.unpack why)
        Right cert -> assertEqual "unknown" (1, 1) (cert.preStateDiff.otherSlots, cert.preStateDiff.unsure)
      -- reading alone leaves nothing behind
      runReaderT (verifyMinimizedWith StrictState vm0 [call "readRemote" [], call "remote" []] 1 [call "remote" []]) env >>= accepted
  , test "asks the RPC nothing to describe states" $
      -- a server that takes connections and never answers
      bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \server -> do
        Socket.bind server (Socket.SockAddrInet 0 (Socket.tupleToHostAddress (127, 0, 0, 1)))
        Socket.listen server 5
        port <- Socket.socketPort server
        forked <- forkEnv
        let env = forked { cfg = forked.cfg { rpcUrl = Just ("http://127.0.0.1:" <> T.pack (show port)) } }
            asked = isJust <$> timeout 200_000 (Socket.accept server)
            txs = [call "count" [], call "noop" []]
        -- an initial state with a slot that was written without being read
        (_, written) <- runReaderT (execTx vm0 (call "writeRemote" [uint 5])) env
        modifyMVar_ env.fetchSession.sharedCache $ \c -> pure c { Fetch.slotCache = mempty }
        runReaderT (verifyMinimized written txs 1 [call "noop" []]) env >>= \case
          Left why -> assertFailure (T.unpack why)
          Right cert -> assertEqual "initial state" Nothing cert.initialStateHash
        runReaderT (minimizeSequence 1000 written txs 1) env >>= \case
          Minimized short _ -> assertEqual "calls" ["noop"] (names short)
          other -> assertFailure (show other)
        asked >>= assertEqual "asked" False
        -- the same server does notice a question
        _ <- timeout 500_000 $ resolveBaseline env 1 [written]
        asked >>= assertEqual "asked on purpose" True
  , test "the initial state hash does not depend on what was loaded" $ do
      env <- forkEnv
      cached <- remoteLoaded env
      let hash v = runReaderT (initialStateHash v) env >>= either (assertFailure . T.unpack) pure
          loaded = putAccount remoteAddr cached vm0
      h <- hash vm0
      assertEqual "hash length" 66 (T.length h)
      hash loaded >>= assertEqual "contract loaded" h
      hash (onSlots remoteAddr (Map.insert 0 7) loaded) >>= assertEqual "slot loaded" h
      changed <- hash (onSlots remoteAddr (Map.insert 0 6) loaded)
      assertBool "slot changed" (changed /= h)
  ]

-- * No proof possible

refusalTests :: TestTree
refusalTests = testGroup "Refuses to certify"
  [ test "a sequence that is not deterministic" $ do
      -- the fork's answer changes between two replays
      env <- (\env -> env { evm2 = Nothing }) <$> forkEnv
      let change = modifyMVar_ env.fetchSession.sharedCache $ \c ->
            pure c { Fetch.slotCache = Map.adjust (+ 1) (remoteAddr, 1) c.slotCache }
          minimize between txs = fst <$> runReaderT (minimizeInterrupted between TargetResult 5000 vm0 txs (length txs - 1)) env
          check between = checkInterrupted between noMask env TargetResult 2 vm0 [call "copyRemote" [], call "noop" []] 1 [call "noop" []]
      minimize change [call "copyRemote" [], call "value" []] >>= notDeterministic
      -- also when the target does not show it
      minimize change [call "copyRemote" [], call "noop" []] >>= notDeterministic
      check change >>= saying "disagree"
      -- it is the change that makes the difference
      minimize (pure ()) [call "copyRemote" [], call "noop" []] >>= \case
        Minimized short _ -> assertEqual "calls" ["noop"] (names short)
        other -> assertFailure (show other)
      check (pure ()) >>= accepted
  , test "FFI, without running it" $ do
      let marker = "minimize-ffi-was-run"
          command f = call f [AbiString marker]
          file = "minimize-ffi-was-run"
      removePathForcibly file
      minimizeIn env0 TargetResult [command "command", call "value" []] >>= failsWith "FFI"
      rejects TargetResult [command "command", call "noop" []] [call "noop" []] "FFI"
      -- only a trial without setA would run the command: not allowed either
      minimizesTo TargetResult [setA 7, command "commandUnlessA", setA 1, call "noop" []] ["noop"]
      minimizesTo StrictState [setA 7, command "commandUnlessA", setA 1, call "noop" []] ["setA", "noop"]
      minimizesTo TargetResult [setA 7, command "commandUnlessA"] ["setA", "commandUnlessA"]
      doesFileExist file >>= assertBool "the command was run" . not
  , test "a fork that is not pinned" $ do
      forked <- forkEnv
      let env = forked { cfg = forked.cfg { rpcBlock = Nothing } }
      minimizeIn env TargetResult [call "noop" []] >>= failsWith "not pinned"
      runReaderT (verifyMinimized vm0 [call "noop" []] 0 [call "noop" []]) env >>= saying "not pinned"
  , test "a sequence that cannot be executed" $
      minimizeIn env0 TargetResult [(call "noop" []) { dst = 0x1234567 }] >>= failsWith "failed"
  , test "a target outside the sequence" $
      run (minimizeSequence 100 vm0 [call "noop" []] 1) >>= failsWith "outside"
  , test "a negative target index" $ do
      run (minimizeSequence 100 vm0 [call "noop" []] (-1)) >>= failsWith "negative"
      run (verifyMinimized vm0 [call "noop" []] (-1) [call "noop" []]) >>= saying "negative"
  , test "a wait as the target" $ do
      let wait = onlyWait (waiting (10, 1) (call "noop" []))
      run (minimizeSequence 100 vm0 [setA 7, wait] 1) >>= failsWith "not a call"
      rejects TargetResult [setA 7, wait] [wait] "not a call"
  , test "finds the call that first touches a point" $ do
      let txs = [call "noop" [], waiting (1, 1) (call "branch" []), setA 7, onlyWait (call "noop" []), call "branch" [], call "branch" [], call "value" []]
          pointsAt i = Set.fromList <$> run (targetCoverage vm0 (take (i + 1) txs))
      wanted <- pointsAt 4
      first <- pointsAt 1
      setting <- pointsAt 2
      found <- run $ findingCalls vm0 txs wanted
      let new = wanted `Set.difference` first `Set.difference` setting
      assertBool "the branch adds points" (not (Set.null new))
      assertEqual "all of them, once" (Set.toAscList wanted) (Set.toAscList (Set.fromList (concatMap snd found)))
      assertEqual "no point twice" (Set.size wanted) (length (concatMap snd found))
      assertEqual "at the first call that branches" (Just (Set.toAscList new)) (lookup 4 found)
      assertBool "not at a later or idle call" (all ((`elem` [0, 1, 2, 4]) . fst) found)
      run (findingCalls vm0 txs mempty) >>= assertEqual "nothing wanted" []
      run (findingCalls vm0 [call "branch" []] new) >>= assertEqual "never touched" []
  , test "leaves the campaign alone" $ do
      let snapshot = (,,) <$> coverageStatsExact env0.coverageRefInit env0.coverageRefRuntime
                          <*> readPrimVar env0.coveragePoints <*> (length <$> readIORef env0.corpusRef)
          branched = [setA 7, call "branch" []]
      before <- snapshot
      _ <- minimizeIn env0 TargetResult (junk ++ branched)
      points <- run $ targetCoverage vm0 branched
      snapshot >>= assertEqual "coverage and corpus" before
      -- the same points come out again: having been seen does not matter
      run (targetCoverage vm0 branched) >>= assertEqual "same points" points
      other <- run $ targetCoverage vm0 [call "branch" []]
      assertBool "the branch shows" (not (null points) && Set.fromList other /= Set.fromList points)
      assertEqual "no duplicates" (length points) (length (nub points))
  ]
  where
  notDeterministic = \case
    NotDeterministic _ -> pure ()
    other -> assertFailure (show other)

-- * Random sequences

genCall :: Gen Tx
genCall = do
  tx <- frequency
    [ (3, (`call` []) <$> elements ["noop", "look", "count", "incC", "decC", "copyAtoB", "ensure", "forgetChild"])
    , (3, (\f x -> call f [uint x]) <$> elements ["setA", "setB", "setC", "failing", "make", "say", "temporary"] <*> elements [0, 7, 9])
    , (1, (\x -> call "pay" [AbiAddress 0xaaaa, uint x]) <$> choose (0, 600)) ]
  d <- frequency [(3, pure (0, 0)), (1, elements [(30, 1), (100, 5)])]
  pure (waiting d tx)

genSequence :: Gen [Tx]
genSequence = do
  n <- choose (0, 14)
  calls <- vectorOf n genCall
  t <- elements [ "both", "value", "late", "creates", "balance", "counted", "reverts", "kind", "branch", "probe"
                , "blockNumber", "asserts", "breaks", "innerRevert" ]
  pure (calls ++ [call t []])

propertyTests :: TestTree
propertyTests = testGroup "Random sequences"
  [ needsSolc name . testProperty name $ withMaxSuccess 60 $
      forAll genSequence $ \txs -> counterexample (show (names txs)) $ ioProperty $ do
        let ix = length txs - 1
        minimizeIn env0 criterion txs >>= \case
          Minimized short cert -> do
            verdict <- run $ verifyMinimizedWith criterion vm0 txs ix short
            oneLess <- mapM (checkMinimized noMask env0 criterion 1 vm0 txs ix) (withoutOne criterion short)
            pure . counterexample (show (names short)) $
              case verdict of
                Left why -> counterexample (T.unpack why) (property False)
                Right _ | not cert.onlyMinimal -> counterexample "budget ran out" (property False)
                _ -> length [ () | Right _ <- oneLess ] === 0
          other -> pure $ counterexample (show other) (property False)
  | criterion <- [TargetResult, StrictState], let name = show criterion <> ": proven, and no single call can go" ]
  where
  -- without one call before the target, or, for an equal outcome, one wait
  withoutOne criterion short = concat
    [ [ take i short ++ [onlyWait tx] ++ drop (i + 1) short | tx.call /= NoCall ]
      ++ [ take i short ++ drop (i + 1) short | criterion == TargetResult ]
    | (i, tx) <- zip [0 .. length short - 2] short ]
