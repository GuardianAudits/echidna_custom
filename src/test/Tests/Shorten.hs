-- | How the sequences of failed tests get shorter at the end of a campaign, see "Echidna.Shorten".
module Tests.Shorten (shortenTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (concurrently, forConcurrently, poll, wait, withAsync)
import Control.Concurrent.MVar (withMVar)
import Control.Concurrent.STM (atomically, dupTChan, modifyTVar', readTVarIO)
import Control.Exception (ErrorCall(..), throwIO, try)
import Control.Monad (forM, forM_, replicateM, replicateM_, void, when)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (evalStateT)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (sort)
import Data.Maybe (catMaybes, isNothing)
import Data.Sequence ((|>))
import Data.Sequence qualified as Seq
import Data.Vector qualified as V
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import EVM.ABI (AbiType(..), AbiValue(..))
import EVM.Types (VM, VMType(Concrete))

import Echidna.ABI (emptyDict)
import Echidna.Errors (errorSummary)
import Echidna.Evm2 (countNote, newEvm2, noteCause)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Execution (updateTests)
import Echidna.HevmQueue (modifyTestRef, modifyTestRefs)
import Echidna.Output.JSON (encodeCampaign)
import Echidna.Shorten
  ( allFuzzersDone, claimTest, markWorkerFinished, releaseTest, replaceUnfinished, runWaiting, waitUntilDoneFor
  , waitUntilDoneWith, withClaim )
import Echidna.Types.Campaign (CampaignConf(..), initialWorkerState)
import Echidna.Types.Config (Env(..), EConfig(..), OperationMode(..), OutputFormat(..), UIConf(..))
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.HevmQueue (HevmQueue(..), ShrinkSummary(..), Unsure(..), newHevmQueue)
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), TestValue(..), didFail)
import Echidna.Types.Tx (Tx(..), TxCall(..), basicTx)
import Echidna.UI (ui)
import Echidna.UI.Report (countUnconfirmed, ppPendingHevm, ppShortened, ppUnconfirmed)

import Tests.Cores (prepare)
import Tests.Supervision (drain, failures, keepingHandlers)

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
      replaceUnfinished env ref (test { state = Large 1, reproducer = [] } :: EchidnaTest)
      late <- readIORef ref
      (late.state, late.reproducer) @?= (Solved, calls)
      -- an echidna worker can open its test again: it counts once, and nobody waits again
      writeIORef ref (test { state = Large 2 } :: EchidnaTest)
      (_, again) <- inTime $ waitUntilDoneWith Nothing env vm
      again @?= summary
  , testCase "a worker that finishes early does not cut shortening while another still fuzzes" $ do
      (env, vm, queue, ref, calls) <- withFailureIn Hevm $ \conf -> conf { workers = Just 2 }
      forM_ [0 .. length env.testRefs - 1] $ \place -> claimTest queue [place] >>= (@?= Just place)
      (_, early) <- inTime $ waitUntilDoneFor 0 (Just 1) env vm
      early @?= ShrinkSummary { shortened = 0, total = 1, timedOut = False }
      (.state) <$> readIORef ref >>= (@?= Large 0)
      readIORef queue.shrinkSummary >>= (@?= Nothing)
      readTVarIO queue.campaignDeadline >>= (@?= Nothing)
      -- the last one has all of the time again, and then ends it for all
      (seconds, late) <- inTime $ waitUntilDoneFor 1 (Just 1) env vm
      assertBool ("it took " <> show seconds <> " seconds") $ seconds >= 1
      late @?= ShrinkSummary { shortened = 0, total = 1, timedOut = True }
      readIORef queue.shrinkSummary >>= (@?= Just late)
      test <- readIORef ref
      (test.state, test.reproducer) @?= (Solved, calls)
  , testCase "a worker that is dead is not waited for" $ do
      (env, vm, queue, _, _) <- withFailureIn Hevm $ \conf -> conf { workers = Just 2 }
      forM_ [0 .. length env.testRefs - 1] $ \place -> claimTest queue [place] >>= (@?= Just place)
      allFuzzersDone env >>= (@?= False)
      markWorkerFinished env 1
      allFuzzersDone env >>= (@?= False)
      (_, summary) <- inTime $ waitUntilDoneFor 0 (Just 1) env vm
      allFuzzersDone env >>= (@?= True)
      summary.timedOut @?= True
  , testCase "a pending hevm failure confirmation is not dropped by shrinkTimeout" $
      -- there from the start, and while the sequences are made shorter
      forM_ [0, 500_000] $ \comesAfter -> do
        (env, vm, queue, ref, _) <- withFailure
        forM_ [0 .. length env.testRefs - 1] $ \place -> claimTest queue [place] >>= (@?= Just place)
        confirmedRef <- newIORef False
        let confirmation = threadDelay 1_500_000 >> writeIORef confirmedRef True
            add = threadDelay comesAfter >> atomically (modifyTVar' queue.waiting (|> confirmation))
        when (comesAfter == 0) add
        (_, (_, summary)) <- inTime $ concurrently (when (comesAfter > 0) add) (waitUntilDoneWith (Just 1) env vm)
        readIORef confirmedRef >>= (@?= True)
        summary @?= ShrinkSummary { shortened = 0, total = 1, timedOut = True }
        (.state) <$> readIORef ref >>= (@?= Solved)
        traverse readTVarIO [queue.underWay, queue.confirming] >>= (@?= [0, 0])
  , testCase "when only hevm had something to do, no sequence was cut short" $ do
      (env, vm, queue, ref, _) <- withFailure
      test <- readIORef ref
      writeIORef ref (test { state = Solved } :: EchidnaTest)
      atomically $ modifyTVar' queue.waiting (|> threadDelay 1_500_000)
      (_, summary) <- inTime $ waitUntilDoneWith (Just 1) env vm
      summary @?= ShrinkSummary { shortened = 1, total = 1, timedOut = False }
      ppShortened env >>= (@?= [])
  , testCase "a confirmation that is interrupted waits again" $ do
      (env, _, queue, _, _) <- withFailure
      timesRef <- newIORef (0 :: Int)
      let job = modifyIORef' timesRef (+ 1) >> readIORef timesRef >>= \n -> when (n == 1) $ threadDelay 60_000_000
      atomically $ modifyTVar' queue.waiting (|> job)
      -- as at the time limit of the campaign
      timeout 200_000 (runWaiting env queue) >>= (@?= Nothing)
      length <$> readTVarIO queue.waiting >>= (@?= 1)
      traverse readTVarIO [queue.underWay, queue.confirming] >>= (@?= [0, 0])
      runWaiting env queue >>= (@?= True)
      readIORef timesRef >>= (@?= 2)
      runWaiting env queue >>= (@?= False)
  , testCase "who waits for a test of another thread goes on as soon as that is done with it" $ do
      (env, vm, queue, ref, _) <- withFailure
      failed <- readIORef ref
      let places = [0 .. length env.testRefs - 1]
      took <- replicateM 3 $ do
        writeIORef ref failed
        forM_ places $ \place -> claimTest queue [place] >>= (@?= Just place)
        withAsync (waitUntilDoneWith (Just 5) env vm) $ \helper -> do
          threadDelay 20_000
          isNothing <$> poll helper >>= assertBool "it did not wait"
          writeIORef ref (failed { state = Solved } :: EchidnaTest)
          began <- getMonotonicTimeNSec
          mapM_ (releaseTest queue) places
          (_, summary) <- inTime $ wait helper
          ended <- getMonotonicTimeNSec
          summary @?= ShrinkSummary { shortened = 1, total = 1, timedOut = False }
          pure $ (ended - began) `div` 1_000_000
      -- a look every 100 ms would come some 80 ms later, each time. The fastest counts: a busy
      -- machine can hold up one of them
      assertBool ("it took " <> show took <> " ms") $ minimum took < 50
      readTVarIO queue.tripwires >>= (@?= 0)
  , testCase "every way to change a test wakes those that wait" $ do
      (env, vm, queue, ref, _) <- withFailure
      failed <- readIORef ref
      let places = [0 .. length env.testRefs - 1]
          done = failed { state = Solved } :: EchidnaTest
          changes =
            [ ("modifyTestRef", modifyTestRef env ref (const (done, ())))
            , ("modifyTestRefs", modifyTestRefs env (\test -> (if didFail test then done else test, ())) (const $ pure ()))
            , ("replaceUnfinished", replaceUnfinished env ref done)
              -- what echidna and symbolic workers do
            , ("updateTests", runReaderT (evalStateT (updateTests $ \test -> pure $ if didFail test then Just done else Nothing) initialWorkerState) env) ]
      -- nobody gives these back: only the change itself can tell that the test is done
      forM_ places $ \place -> claimTest queue [place] >>= (@?= Just place)
      forM_ changes $ \(name, change) -> do
        writeIORef ref failed
        withAsync (waitUntilDoneWith Nothing env vm) $ \helper -> do
          threadDelay 100_000
          isNothing <$> poll helper >>= assertBool (name <> ": it did not wait")
          change
          (seconds, summary) <- inTime $ wait helper
          assertBool (name <> ": it took " <> show seconds <> " seconds") $ seconds < 20
          summary @?= ShrinkSummary { shortened = 1, total = 1, timedOut = False }
      readTVarIO queue.tripwires >>= (@?= 0)
      errorSummary env >>= (@?= [])
  , testCase "a change that nobody is told of ends the wait later, and counts as a mistake" $ do
      (env0, vm, queue, ref, _) <- withFailure
      let env = env0 { hevmQueue = Just queue { tripwireMicros = 300_000 } } :: Env
      failed <- readIORef ref
      forM_ [0 .. length env.testRefs - 1] $ \place -> claimTest queue [place] >>= (@?= Just place)
      withAsync (waitUntilDoneWith Nothing env vm) $ \helper1 ->
        withAsync (waitUntilDoneWith Nothing env vm) $ \helper2 -> do
          -- more than one look, which finds nothing and is no mistake
          threadDelay 1_000_000
          isNothing <$> poll helper1 >>= assertBool "helper1 did not wait"
          isNothing <$> poll helper2 >>= assertBool "helper2 did not wait"
          readTVarIO queue.tripwires >>= (@?= 0)
          writeIORef ref (failed { state = Solved } :: EchidnaTest)
          (_, s1) <- inTime $ wait helper1
          (_, s2) <- inTime $ wait helper2
          s1 @?= ShrinkSummary { shortened = 1, total = 1, timedOut = False }
          s2 @?= ShrinkSummary { shortened = 1, total = 1, timedOut = False }
      readTVarIO queue.tripwires >>= assertBool "tripwire did not fire" . (>= 1)
      errorSummary env >>= (@?= [("MissedWake", 1)])
  , testCase "hevm runs no more than two at once" $ do
      (env, vm, queue, _, _) <- withFailureIn Hevm $ \conf -> conf { workers = Just 4, shrinkLimit = 0 }
      runningRef <- newIORef (0 :: Int)
      mostRef <- newIORef (0 :: Int)
      let job = do
            now <- atomicModifyIORef' runningRef $ \n -> (n + 1, n + 1)
            atomicModifyIORef' mostRef $ \most -> (max most now, ())
            threadDelay 50_000
            atomicModifyIORef' runningRef $ \n -> (n - 1, ())
      atomically $ modifyTVar' queue.waiting (<> Seq.replicate 12 job)
      void $ inTime $ forConcurrently [0 .. 3] $ \worker -> waitUntilDoneFor worker (Just 60) env vm
      readIORef mostRef >>= (@?= 2)
      null <$> readTVarIO queue.waiting >>= (@?= True)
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
      traverse readTVarIO [queue.underWay, queue.tripwires] >>= (@?= [0, 0])
  , testCase "each of them has a machine of its own" $ when Evm2.available $ do
      (env, vm, _, ref, _) <- withFailureIn FastEvm id
      void $ inTime $ concurrently (waitUntilDoneWith (Just 100) env vm) (waitUntilDoneWith (Just 100) env vm)
      test <- readIORef ref
      test.state @?= Solved
      [ name | Tx { call = SolCall (name, _) } <- test.reproducer ] @?= ["first", "second", "third", "fourth"]
      -- nobody has used the common one
      unused <- forM env.evm2 $ \evm2 -> isNothing <$> withMVar evm2.replayer readIORef
      unused @?= Just True
  , testCase "without evm2 the log says that the time to shorten was over" $ keepingHandlers $ do
      (env0, vm, _, ref, _) <- withFailure
      let env = env0
            { hevmQueue = Nothing
            , cfg = env0.cfg
                { uiConf = UIConf { maxTime = Just 0, operationMode = NonInteractive None }
                , campaignConf = env0.cfg.campaignConf { cores = [], shrinkLimit = 1_000_000_000, shrinkTimeout = Just 1 } } }
      told <- atomically $ dupTChan env.eventQueue
      void $ inTime $ runReaderT (ui vm emptyDict [] Nothing) env
      failures <$> drain told >>= (@?= ["Shortening deadline reached (shrinkTimeout)"])
      test <- readIORef ref
      assertBool "the test is not open to be shortened" $ case test.state of { Large _ -> True; _ -> False }
  , reportTests
  ]

-- | What the report and the JSON output say about all this
reportTests :: TestTree
reportTests = testGroup "Report"
  [ testCase "sequences that the deadline cut short" $ do
      (env, vm, queue, _, _) <- withFailure
      forM_ [0 .. length env.testRefs - 1] $ \place -> claimTest queue [place] >>= (@?= Just place)
      ppShortened env >>= (@?= [])
      json env >>= \text -> do
        text `has` "\"unconfirmed\":0"
        forM_ ["shrinkTimedOut", "failedTotal", "pendingConfirmations"] $ hasNot text
      void $ inTime $ waitUntilDoneWith (Just 1) env vm
      ppShortened env >>= (@?= ["Shortening deadline reached: partially shortened (0/1)"])
      json env >>= \text -> forM_ ["\"shrinkTimedOut\":true", "\"shortened\":0", "\"failedTotal\":1", "\"unconfirmed\":0"] $ has text
  , testCase "failures that hevm has not seen" $ do
      (env, _, queue, ref, calls) <- withFailure
      ppPendingHevm env >>= (@?= [])
      atomically $ modifyTVar' queue.unsure (Unsure { ref, txs = calls, second = Nothing } :)
      ppPendingHevm env >>= (@?= ["Unconfirmed evm2 failures waiting for hevm: 1"])
      json env >>= (`has` "\"pendingConfirmations\":1")
  , testCase "each way in which the engines do not agree counts" $ do
      (env0, _, _, _, _) <- withFailure
      countUnconfirmed env0 >>= (@?= 0)
      evm2 <- newEvm2 1
      let env = env0 { evm2 = Just evm2 }
      countUnconfirmed env >>= (@?= 0)
      -- as 'Echidna.Execution' and 'Echidna.Shorten' name them
      forM_ ["hevm fails, evm2 does not: a after call 3", "hevm does not confirm the failure of a", "hevm does not confirm the shorter sequence for a"] $ noteCause evm2
      forM_ ["evm2: DIFFERENT: a", "evm2: sequences checked in hevm, DIFFERENT", "evm2: a run of a foundry worker ends differently"] $ countNote evm2
      forM_ ["evm2: sequences checked in hevm, same", "evm2: gas differs from hevm: a", "evm2: state sent to the machine"] $ countNote evm2
      countUnconfirmed env >>= (@?= 6)
      ppUnconfirmed env >>= (@?= ["Unconfirmed engine disagreements: 6"])
      json env >>= (`has` "\"unconfirmed\":6")
  ]
  where
  json env = BL.toStrict <$> encodeCampaign env 0 []
  has text part = assertBool (show part <> " is not in " <> show text) $ part `BS8.isInfixOf` text
  hasNot text part = assertBool (show part <> " is in " <> show text) $ not $ part `BS8.isInfixOf` text

-- | A campaign in which one test has failed, with more calls than it needs. hevm runs all of it.
withFailure :: IO (Env, VM Concrete, HevmQueue, IORef EchidnaTest, [Tx])
withFailure = withFailureIn Hevm id

-- | The same with this engine for the attempts, and with other settings.
withFailureIn :: Engine -> (CampaignConf -> CampaignConf) -> IO (Env, VM Concrete, HevmQueue, IORef EchidnaTest, [Tx])
withFailureIn engine change = do
  (env0, vm, _) <- prepare "cores/Cores.sol" "Steps" engine $ \conf -> change conf { cores = [Foundry], workers = Just 1, shrinkLimit = 60 }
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
