-- | What happens to a worker that crashes, see 'runSupervised', and which kind
-- of worker each number is.
module Tests.Supervision (supervisionTests) where

import Control.Concurrent (ThreadId, forkFinally, threadDelay, throwTo)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Exception
  ( AsyncException(..), ErrorCall(..), Exception(..), SomeException, asyncExceptionFromException
  , asyncExceptionToException, throwIO, try )
import Control.Monad (when)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Map.Strict qualified as Map
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (arbitraryBoundedEnum, forAll, listOf1, testProperty, (===))

import Echidna.ABI (GenDict(..), emptyDict)
import Echidna.Types.Campaign (WorkerState(..), initialWorkerState)
import Echidna.Types.Core (CoreKind(..), coreOf)
import Echidna.UI (maxWorkerRestarts, runSupervised, withEarlier, withoutCounts)

-- | Somebody wants the thread to end, but not with an 'AsyncException'
data Leave = Leave
  deriving (Eq, Show)

instance Exception Leave where
  toException = asyncExceptionToException
  fromException = asyncExceptionFromException

supervisionTests :: TestTree
supervisionTests = testGroup "Supervision of workers"
  [ testCase "a worker that does not crash runs once" $ do
      (result, runs, restarts) <- supervised $ \_ -> pure "done"
      result @?= Right "done"
      runs @?= [0]
      restarts @?= []

  , testCase "after two crashes the third run ends well" $ do
      (result, runs, restarts) <- supervised $ \n -> do
        when (n < 2) $ crash n
        pure "done"
      result @?= Right "done"
      runs @?= [0, 1, 2]
      restarts @?= [(1, "crash 0"), (2, "crash 1")]

  , testCase "a worker that always crashes stays dead after the last restart" $ do
      (result, runs, restarts) <- supervised crash
      result @?= Left ("crash " <> show maxWorkerRestarts)
      runs @?= [0 .. maxWorkerRestarts]
      restarts @?= [ (n, "crash " <> show (n - 1)) | n <- [1 .. maxWorkerRestarts] ]

  , testCase "without restarts the first crash is the last" $ do
      result <- runSupervised 0 crash $ \_ _ -> assertFailure "restarted"
      either displayException (\() -> "no crash") result @?= "crash 0"

  , testCase "an asynchronous exception that the run throws goes through" $ do
      result <- try $ supervised $ \_ -> throwIO ThreadKilled
      either Left (const $ Right ()) result @?= Left ThreadKilled

  , testCase "a worker that is killed does not come back" $
      interrupted ThreadKilled >>= (@?= (Just ThreadKilled, 1))

  , testCase "nor with an asynchronous exception of another type" $
      interrupted Leave >>= (@?= (Just Leave, 1))

  , testCase "a worker that is killed between two runs does not come back" $ do
      runsRef <- newIORef (0 :: Int)
      result <- try $ runSupervised maxWorkerRestarts (\n -> modifyIORef' runsRef (+ 1) >> crash n) $
        \_ _ -> throwIO ThreadKilled
      either Left (const $ Right ()) result @?= Left ThreadKilled
      readIORef runsRef >>= (@?= 1)

  , testCase "what a worker did before a crash still counts" $ do
      let before = initialWorkerState
            { ncalls = 10, ncallseqs = 2, totalGas = 100, usedStarts = Map.singleton Foundry (3, 1), genDict = emptyDict { defSeed = 7 } }
          after = initialWorkerState
            { ncalls = 5, ncallseqs = 1, totalGas = 50, usedStarts = Map.singleton Foundry (1, 1), genDict = emptyDict { defSeed = 11 } }
          counts (worker :: WorkerState) = (worker.ncalls, worker.ncallseqs, worker.totalGas, worker.usedStarts, worker.genDict.defSeed)
      counts (withEarlier 10 before after) @?= (15, 3, 150, Map.singleton Foundry (4, 2), 7)
      counts (withEarlier 10 before $ withoutCounts after) @?= counts before

  , testGroup "coreOf"
      [ testCase "without kinds all are echidna workers" $
          map (coreOf []) numbers @?= map (const Echidna) numbers
      , testCase "one kind is that of all" $
          map (coreOf [Foundry]) numbers @?= map (const Foundry) numbers
      , testCase "several kinds come again and again" $ do
          let kinds = [Echidna, Medusish, Foundry]
          map (coreOf kinds) [0 .. 6] @?= [Echidna, Medusish, Foundry, Echidna, Medusish, Foundry, Echidna]
          map (coreOf kinds) [-4 .. -1] @?= [Foundry, Echidna, Medusish, Foundry]
          coreOf kinds 3_000_001 @?= Medusish
      , testProperty "the kind is the one at the remainder" $
          forAll (listOf1 arbitraryBoundedEnum) $ \kinds worker ->
            Just (coreOf kinds worker) === lookup (worker `mod` length kinds) (zip [0 ..] kinds)
      ]
  ]
  where
  numbers = [minBound, -7, -1, 0, 1, 2, 1_000_003, maxBound]

crash :: Int -> IO a
crash n = throwIO $ ErrorCall $ "crash " <> show n

-- | How it ended, the numbers of all runs, and those of the restarts with the reasons
supervised :: (Int -> IO String) -> IO (Either String String, [Int], [(Int, String)])
supervised act = do
  runsRef <- newIORef []
  restartsRef <- newIORef []
  result <- runSupervised maxWorkerRestarts (\n -> modifyIORef' runsRef (n :) >> act n) $ \n e ->
    modifyIORef' restartsRef ((n, displayException e) :)
  (either (Left . displayException) Right result,,)
    <$> (reverse <$> readIORef runsRef) <*> (reverse <$> readIORef restartsRef)

-- | Throw this to a worker in the middle of its first run: what ended the worker, and
-- how often it ran. With a restart it would not end in time.
interrupted :: Exception e => e -> IO (Maybe e, Int)
interrupted e = do
  runsRef <- newIORef 0
  started <- newEmptyMVar
  ended <- newEmptyMVar :: IO (MVar (Either SomeException (Either SomeException ())))
  worker <- forkFinally
    (runSupervised maxWorkerRestarts (\_ -> modifyIORef' runsRef (+ 1) >> putMVar started () >> threadDelay 60_000_000) $ \_ _ -> pure ())
    (putMVar ended) :: IO ThreadId
  takeMVar started
  throwTo worker e
  timeout 10_000_000 (takeMVar ended) >>= \case
    Nothing -> assertFailure "the worker goes on"
    Just (Right _) -> assertFailure "the exception did not go through"
    Just (Left why) -> (fromException why,) <$> readIORef runsRef
