-- | How the sequences of failed tests get shorter at the end of a campaign, see "Echidna.Shorten".
module Tests.Shorten (shortenTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently)
import Control.Concurrent.STM (atomically, modifyTVar', readTVarIO)
import Control.Exception (ErrorCall(..), throwIO, try)
import Control.Monad (forM_, replicateM_)
import Data.IORef (IORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (catMaybes)
import Data.Sequence ((|>))
import Data.Vector qualified as V
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import EVM.ABI (AbiType(..), AbiValue(..))
import EVM.Types (VM, VMType(Concrete))

import Echidna.Shorten (claimTest, releaseTest, replaceUnfinished, waitUntilDoneBy, waitUntilDoneWith, withClaim)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.HevmQueue (HevmQueue(..), ShrinkSummary(..), newHevmQueue)
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), TestValue(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), basicTx)
import Tests.Cores (prepare)

shortenTests :: TestTree
shortenTests = testGroup "Shortening at the end of a campaign"
  [ testCase "two threads never have the same test" $ do
      queue <- newHevmQueue
      replicateM_ 200 $ do
        (one, other) <- concurrently (claimTest queue [0, 1]) (claimTest queue [0, 1])
        sort (catMaybes [one, other]) @?= [0, 1]
        claimTest queue [0, 1] >>= (@?= Nothing)
        releaseTest queue 0
        claimTest queue [0, 1] >>= (@?= Just 0)
        mapM_ (releaseTest queue) [0, 1]
      -- the first one of the list that is free
      claimTest queue [1, 0] >>= (@?= Just 1)
      claimTest queue [1, 0] >>= (@?= Just 0)
      claimTest queue [] >>= (@?= Nothing)
  , testCase "a test is free again however its thread ended" $ do
      queue <- newHevmQueue
      failed <- try $ withClaim queue [0] $ \place -> do
        place @?= Just 0
        claimTest queue [0] >>= (@?= Nothing)
        throwIO $ ErrorCall "in the middle"
      failed @?= (Left (ErrorCall "in the middle") :: Either ErrorCall ())
      readTVarIO queue.claimed >>= (@?= mempty)
      -- as at the deadline
      timeout 50_000 (withClaim queue [0] $ \_ -> threadDelay 60_000_000) >>= (@?= Nothing)
      claimTest queue [0] >>= (@?= Just 0)
      -- who got nothing gives nothing back
      withClaim queue [0] (@?= Nothing)
      claimTest queue [0] >>= (@?= Nothing)
  , testCase "at the deadline a failed test keeps its sequence and counts as done" $ do
      (env, vm, queue, ref, calls) <- withFailure
      -- another thread has the test and never comes to an end
      forM_ [0 .. length env.testRefs - 1] $ \place -> claimTest queue [place] >>= (@?= Just place)
      (seconds, summary) <- inTime $ waitUntilDoneWith (Just 1) env vm
      assertBool ("it took " <> show seconds <> " seconds") $ seconds >= 1 && seconds < 20
      summary @?= ShrinkSummary { shortened = 0, total = 1, timedOut = True }
      readIORef queue.shrinkSummary >>= (@?= Just summary)
      test <- readIORef ref
      (test.state, test.reproducer) @?= (Solved, calls)
      -- what that thread finds after it is too late
      replaceUnfinished ref (test { state = Large 1, reproducer = [] } :: EchidnaTest)
      late <- readIORef ref
      (late.state, late.reproducer) @?= (Solved, calls)
      -- an echidna worker can open its test again: it counts once, and nobody waits again
      writeIORef ref (test { state = Large 2 } :: EchidnaTest)
      (_, again) <- inTime $ waitUntilDoneWith Nothing env vm
      again @?= summary
  , testCase "the deadline ends what hevm is running for a worker" $ do
      (env, vm, queue, ref, _) <- withFailure
      test <- readIORef ref
      writeIORef ref (test { state = Solved } :: EchidnaTest)
      atomically $ modifyTVar' queue.waiting (|> threadDelay 60_000_000)
      now <- getMonotonicTimeNSec
      (_, summary) <- inTime $ waitUntilDoneBy (Just $ now + 200_000_000) env vm
      summary @?= ShrinkSummary { shortened = 1, total = 1, timedOut = True }
      readTVarIO queue.underWay >>= (@?= 0)
  , testCase "when all is done nobody waits" $ do
      (env, vm, queue, ref, calls) <- withFailure
      test <- readIORef ref
      writeIORef ref (test { state = Solved } :: EchidnaTest)
      forM_ [Just 60, Just 0, Nothing] $ \limit -> do
        (seconds, summary) <- inTime $ waitUntilDoneWith limit env vm
        assertBool ("it took " <> show seconds <> " seconds") $ seconds < 10
        summary @?= ShrinkSummary { shortened = 1, total = 1, timedOut = False }
      readIORef queue.shrinkSummary >>= (@?= Nothing)
      (.reproducer) <$> readIORef ref >>= (@?= calls)
  , testCase "workers that wait make the sequence shorter themselves" $ do
      (env, vm, queue, ref, _) <- withFailure
      -- no thread runs beside them
      (_, (one, other)) <- inTime $ concurrently (waitUntilDoneWith (Just 100) env vm) (waitUntilDoneWith (Just 100) env vm)
      [one, other] @?= replicate 2 ShrinkSummary { shortened = 1, total = 1, timedOut = False }
      test <- readIORef ref
      test.state @?= Solved
      [ name | Tx { call = SolCall (name, _) } <- test.reproducer ] @?= ["first", "second", "third", "fourth"]
      readTVarIO queue.claimed >>= (@?= mempty)
      readTVarIO queue.underWay >>= (@?= 0)
  ]

-- | A campaign in which one test has failed, with more calls than it needs. hevm runs all of it.
withFailure :: IO (Env, VM Concrete, HevmQueue, IORef EchidnaTest, [Tx])
withFailure = do
  (env0, vm, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { cores = [Foundry], workers = Just 1, shrinkLimit = 60 }
  queue <- newHevmQueue
  let
    env = env0 { hevmQueue = Just queue }
    call name arguments = basicTx name arguments 0x10000 env.cfg.solConf.contractAddr 1_000_000 (0, 0)
    calls =
      [ call "first" [AbiUInt 8 4], call "first" [AbiUInt 8 5], call "second" [AbiUInt 256 2], call "second" [AbiUInt 256 4]
      , call "third" [AbiInt 64 (-1), AbiAddress 5]
      , call "fourth" [AbiArrayDynamic (AbiUIntType 16) $ V.fromList [AbiUInt 16 1000]] ]
  tests <- traverse (\ref -> (ref,) <$> readIORef ref) env.testRefs
  case [ found | found@(_, EchidnaTest { testType = AssertionTest _ ("fourth", _) _ }) <- tests ] of
    [(ref, test)] -> do
      writeIORef ref test { state = Large 0, value = BoolValue False, reproducer = calls, workerId = Just 0 }
      pure (env, vm, queue, ref, calls)
    _ -> assertFailure "no such test"

-- | How many seconds it took. Without an end the test fails.
inTime :: IO a -> IO (Word64, a)
inTime act = do
  began <- getMonotonicTimeNSec
  result <- timeout 120_000_000 act >>= maybe (assertFailure "it does not end") pure
  ended <- getMonotonicTimeNSec
  pure ((ended - began) `div` 1_000_000_000, result)
