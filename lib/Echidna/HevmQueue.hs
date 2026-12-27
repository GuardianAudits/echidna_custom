-- | hevm has the last word about every failure, but it can be fifty times slower
-- than evm2, and a sequence of a foundry worker can have five times 'seqLen'
-- calls. A worker that waits for that stands still when it finds most. So what
-- hevm has to run for foundry workers waits here, and a thread beside the
-- workers does it, see "Echidna.Shorten".
module Echidna.HevmQueue
  ( later
  , goesBeside
  , unsureTests
  , isShortenedLater
  , hasWaiting
  , waitingFolder
  ) where

import Control.Concurrent.STM
import Control.Exception (IOException, handle)
import Control.Monad (forM_, unless, when)
import Data.Aeson (encodeFile)
import Data.Hashable (hash)
import Data.IORef (IORef)
import Data.List (delete)
import Data.Maybe (isJust)
import Data.Sequence ((|>))
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath (takeDirectory, (</>), (<.>))
import UnliftIO.Exception (throwIO, tryAny)

import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(..), coreOf)
import Echidna.Types.HevmQueue
import Echidna.Types.Test (EchidnaTest(..), isOptimizationTest)
import Echidna.Types.Tx (Tx)

-- | Run this beside the workers, or at once where nobody does that. For the
-- failure of a test the test and the sequence are given too: it must not be
-- found a second time meanwhile, and the sequence lies in a folder until hevm
-- has seen it. If the program is stopped before, the next start runs it again.
-- Failures hold little more than their calls, and there is one at most for each
-- test. Anything else can hold many states, so only one of these waits.
later :: Env -> CoreKind -> Maybe (IORef EchidnaTest, EchidnaTest, [Tx]) -> IO () -> IO ()
later env kind failure run = case env.hevmQueue of
  Just queue | goesBeside env kind -> do
    -- first the file: the other thread may be done with it at once
    forM_ failure $ \(_, test, txs) -> forM_ (fileFor test) $ \file -> handle ignore $ do
      createDirectoryIfMissing True $ takeDirectory file
      encodeFile file txs
    let ended = forM_ failure $ \(ref, test, _) -> do
          atomically $ modifyTVar' queue.unsure (delete ref)
          forM_ (fileFor test) $ handle ignore . removeFile
        -- not when the thread is killed in the middle: then the file has to stay
        job = tryAny run >>= \result -> ended >> either throwIO pure result
    fits <- atomically $ do
      fits <- (isJust failure ||) . null <$> readTVar queue.waiting
      when fits $ do
        modifyTVar' queue.waiting (|> job)
        forM_ failure $ \(ref, _, _) -> modifyTVar' queue.unsure (ref :)
      pure fits
    unless fits job
  _ -> run
  where
  fileFor test = (\dir -> dir </> waitingFolder </> show (abs $ hash $ show test.testType) <.> "txt") <$> env.cfg.campaignConf.corpusDir
  ignore :: IOException -> IO ()
  ignore _ = pure ()

-- | A folder in the corpus folder
waitingFolder :: FilePath
waitingFolder = "waiting"

-- | Whether a worker of this kind goes on while hevm runs.
goesBeside :: Env -> CoreKind -> Bool
goesBeside env kind = isJust env.hevmQueue && kind == Foundry

-- | The tests that failed in evm2 and that hevm has not looked at yet.
unsureTests :: Env -> IO [IORef EchidnaTest]
unsureTests env = maybe (pure []) (readTVarIO . (.unsure)) env.hevmQueue

-- | Whether the worker that found this failure leaves it to the other thread to
-- make the sequence shorter.
isShortenedLater :: Env -> EchidnaTest -> Bool
isShortenedLater env test = isJust env.hevmQueue && not (isOptimizationTest test)
  && (coreOf env.cfg.campaignConf.cores <$> test.workerId) == Just Foundry

hasWaiting :: Env -> IO Bool
hasWaiting env = case env.hevmQueue of
  Nothing -> pure False
  Just queue -> atomically $ (\jobs n -> not (null jobs) || n > 0) <$> readTVar queue.waiting <*> readTVar queue.underWay
