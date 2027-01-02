-- | hevm has the last word about every failure, but it can be fifty times slower
-- than evm2, and a sequence that began at a saved state can have five times 'seqLen'
-- calls. A worker that waits for that stands still when it finds most. So what
-- hevm has to run for other workers than those of Echidna waits here, and a
-- thread beside the workers does it, see "Echidna.Shorten".
module Echidna.HevmQueue
  ( later
  , goesBeside
  , unsureTests
  , testsWithSecond
  , isShortenedLater
  , hasWaiting
  , bumpWake
  , bumpWakeIO
  , modifyTestRef
  , modifyTestRefs
  , noteWaiting
  , waitingFolder
  ) where

import Control.Concurrent.STM
import Control.Exception (IOException, handle)
import Control.Monad (forM_, unless, when)
import Data.Aeson (encodeFile)
import Data.Either (isRight)
import Data.Hashable (hash)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (find)
import Data.Maybe (isJust, isNothing)
import Data.Sequence ((|>))
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath (takeDirectory, (</>), (<.>))
import UnliftIO.Exception (finally, throwIO, tryAny)

import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(..), coreOf)
import Echidna.Types.HevmQueue
import Echidna.Types.Test (EchidnaTest(..), TestState(..), isOptimizationTest)
import Echidna.Types.Tx (Tx)
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Worker (pushCampaignEvent)

-- | Run this beside the workers, or at once where nobody does that. For the
-- failure of a test the test and the sequence are given too: the sequence lies in
-- a folder until hevm has run it. If the program is stopped before, the next start
-- runs it again. Failures hold little more than their calls, and there are two at
-- most for each test. Anything else can hold many states, so only one of these waits.
later :: Env -> CoreKind -> Maybe (IORef EchidnaTest, EchidnaTest, [Tx]) -> IO () -> IO ()
later env kind failure run = case env.hevmQueue of
  Just queue | goesBeside env kind -> case failure of
    Just (ref, test, txs) -> failed queue ref (fileFor test txs) txs
    Nothing -> do
      fits <- atomically $ do
        fits <- null <$> readTVar queue.waiting
        fits <$ when fits (modifyTVar' queue.waiting (|> run) >> bumpWake queue)
      unless fits $ run `finally` bumpWakeIO env
  _ -> run
  where
  failed queue ref file txs = do
    -- first the file: the other thread may be done with it at once
    forM_ file $ \path -> handle ignore $ createDirectoryIfMissing True (takeDirectory path) >> encodeFile path txs
    let forget = forM_ file $ handle ignore . removeFile
        -- not after an error, and not when the thread is killed in the middle:
        -- then nobody knows whether hevm confirms it, and the file has to stay
        job = do
          result <- tryAny run
          when (isRight result) forget
          test <- readIORef ref
          atomically (next queue ref test) >>= mapM_ (.forget)
          either throwIO pure result
    unneeded <- atomically $ readTVar queue.unsure >>= \tests -> case find ((== ref) . (.ref)) tests of
      Nothing -> do
        writeTVar queue.unsure $ Unsure { ref, txs, second = Nothing } : tests
        modifyTVar' queue.waiting (|> job)
        bumpWake queue
        pure False
      -- the same sequence again: its file is the one that is needed
      Just known | txs `elem` known.txs : maybe [] (\second -> [second.txs]) known.second -> pure False
      Just known | isNothing known.second -> do
        writeTVar queue.unsure $ known { second = Just Second { txs, run = job, forget } } : filter ((/= ref) . (.ref)) tests
        bumpWake queue
        pure False
      _ -> pure True
    when unneeded forget
  -- hevm has run a sequence of this test. If it refused it, the second one is
  -- next, behind those that wait. Otherwise nobody needs that one.
  next queue ref test = do
    bumpWake queue
    tests <- readTVar queue.unsure
    let others = filter ((/= ref) . (.ref)) tests
    case (test.state, find ((== ref) . (.ref)) tests >>= (.second)) of
      (Open, Just second) -> do
        writeTVar queue.unsure $ Unsure { ref, txs = second.txs, second = Nothing } : others
        modifyTVar' queue.waiting (|> second.run)
        pure Nothing
      (_, second) -> second <$ writeTVar queue.unsure others
  fileFor test txs = (\dir -> dir </> waitingFolder </> show (abs $ hash (show test.testType, txs)) <.> "txt") <$> env.cfg.campaignConf.corpusDir
  ignore :: IOException -> IO ()
  ignore _ = pure ()

-- | A folder in the corpus folder
waitingFolder :: FilePath
waitingFolder = "waiting"

-- | Whether a worker of this kind goes on while hevm runs.
goesBeside :: Env -> CoreKind -> Bool
goesBeside env kind = isJust env.hevmQueue && kind /= Echidna

-- | The tests that failed in evm2 and that hevm has not looked at yet.
unsureTests :: Env -> IO [IORef EchidnaTest]
unsureTests env = maybe (pure []) (fmap (fmap (.ref)) . readTVarIO . (.unsure)) env.hevmQueue

-- | Those of them that nobody has to look at until hevm has.
testsWithSecond :: Env -> IO [IORef EchidnaTest]
testsWithSecond env = case env.hevmQueue of
  Nothing -> pure []
  Just queue -> (\tests -> [ ref | Unsure { ref, second = Just _ } <- tests ]) <$> readTVarIO queue.unsure

-- | Whether the worker that found this failure leaves it to the other thread to
-- make the sequence shorter.
isShortenedLater :: Env -> EchidnaTest -> Bool
isShortenedLater env test = isJust env.hevmQueue && not (isOptimizationTest test)
  && maybe False (goesBeside env . coreOf env.cfg.campaignConf.cores) test.workerId

-- | Whether something waits for hevm, or a thread is at that or shortens a sequence.
hasWaiting :: Env -> IO Bool
hasWaiting env = case env.hevmQueue of
  Nothing -> pure False
  Just queue -> atomically $ (\jobs n -> not (null jobs) || n > 0) <$> readTVar queue.waiting <*> readTVar queue.underWay

-- | Let the threads that wait look again. In the same step as the change that they have to see,
-- or after it, never before.
bumpWake :: HevmQueue -> STM ()
bumpWake queue = modifyTVar' queue.wake (+ 1)

bumpWakeIO :: Env -> IO ()
bumpWakeIO env = forM_ env.hevmQueue $ atomically . bumpWake

-- | Change a test, and let the threads that wait look again. The tests are no 'TVar's, so those
-- would not see it else. Whoever changes a test of a campaign does it with this or with
-- 'modifyTestRefs', also where no other thread waits for that test today.
modifyTestRef :: Env -> IORef EchidnaTest -> (EchidnaTest -> (EchidnaTest, a)) -> IO a
modifyTestRef env ref change = atomicModifyIORef' ref change `finally` bumpWakeIO env

-- | The same for all tests, in their order. The last argument writes down what came of it, and
-- only after that the others look: they must not see the tests without it.
modifyTestRefs :: Env -> (EchidnaTest -> (EchidnaTest, a)) -> ([a] -> IO b) -> IO b
modifyTestRefs env change note =
  (traverse (`atomicModifyIORef'` change) env.testRefs >>= note) `finally` bumpWakeIO env

-- | At the end, or when the program is stopped: say where the failures are that hevm has not seen.
noteWaiting :: Env -> IO ()
noteWaiting env = do
  unsure <- length <$> unsureTests env
  when (unsure > 0) $ pushCampaignEvent env $ Failure $
    "stopped before hevm could confirm " <> show unsure <> " failures of evm2, "
      <> maybe "and there is no corpusDir to keep them in" (\dir -> "they are in " <> dir <> "/" <> waitingFolder <> " and run again at the next start") env.cfg.campaignConf.corpusDir
