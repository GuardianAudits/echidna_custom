-- | What happens to a worker that crashes, see 'runSupervised', and which kind
-- of worker each number is.
module Tests.Supervision (supervisionTests, drain, failures, keepingHandlers) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, killThread, myThreadId, threadDelay, throwTo)
import Control.Concurrent.MVar (MVar, newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.STM (TChan, atomically, dupTChan, tryReadTChan)
import Control.Exception
  ( AsyncException(..), ErrorCall(..), Exception(..), SomeException, asyncExceptionFromException
  , asyncExceptionToException, finally, throwIO, try )
import Control.Monad (forM, forM_, unless, void, when)
import Control.Monad.Reader (runReaderT)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as BL
import Data.Either (isRight)
import Data.IORef (atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf, isSuffixOf, sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Conc.Signal (setHandler)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (arbitraryBoundedEnum, forAll, listOf1, testProperty, (===))

import Echidna.ABI (GenDict(..), emptyDict)
import Echidna.Config (defaultConfig)
import Echidna.Output.JSON (encodeCampaign)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config
  ( EConfig(..), Env(..), InitialCorpusReplayState(..), OperationMode(..), OutputFormat(..), UIConf(..)
  , initialCorpusReplayComplete, markInitialCorpusReplayWorkerComplete, resetInitialCorpusReplayState )
import Echidna.Types.Core (CoreKind(..), coreOf)
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerType(..))
import Echidna.UI
  ( CampaignAbortedException(..), Restart(..), StartFile, WorkerLife(..), WorkerRun(..)
  , belowWorkerFloor, budgetOf, campaign, maxSymbolicRestarts, maxWorkerRestarts, onceIf, restartRefillSec
  , runSupervised, runSupervisedBudget, superviseWorker, totalRestarts, ui, withEarlier, withoutCounts, workerStates )

import Tests.Cores (prepareWith)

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

  , testGroup "the budget of restarts"
      [ testCase "crashes one after the other use it up" $
          refilling [1, 1, 1, 1] >>= (@?= (False, [1, 2, 3]))
      , testCase "a worker that crashes less than once an hour always comes back" $
          refilling (replicate 10 $ hour + 1) >>= (@?= (True, replicate 10 1))
      , testCase "an hour gives back one restart" $
          refilling [1, 1, 1, hour, 1] >>= (@?= (False, [1, 2, 3, 3]))
      , testCase "and a long time no more than there were" $
          refilling [100 * hour, 1, 1, 1] >>= (@?= (False, [1, 2, 3]))
      ]

  , testGroup "the life of a worker"
      [ testCase "after a crash it goes on with what is left" $ do
          (life, events) <- mockLife 0
          nowRef <- newIORef 0
          runsRef <- newIORef []
          resetsRef <- newIORef (0 :: Int)
          let
            reached ncalls totalGas = writeIORef life.stateRef initialWorkerState { ncalls, totalGas }
            work :: WorkerRun -> IO ()
            work given = do
              isFirst <- null <$> readIORef runsRef
              modifyIORef' runsRef ((given.seed, given.testLimit, fst <$> given.startFiles, given.timeLeft) :)
              if isFirst
                then do
                  mapM_ snd $ take 1 given.startFiles
                  reached 12 300
                  modifyIORef' nowRef (+ 4_000_000_000)
                  crash 1
                else reached given.testLimit 700
          superviseWorker life
            { run = work, clock = readIORef nowRef, timeLimit = Just 10, startFiles = threeFiles
            , resetMachine = modifyIORef' resetsRef (+ 1) }
          -- two workers, so the seeds of the first runs are 100 and 101
          reverse <$> readIORef runsRef >>= (@?= [(100, 50, ["a", "b", "c"], 10_000_000), (102, 38, ["b", "c"], 6_000_000)])
          readIORef resetsRef >>= (@?= 1)
          states <- workerStates 10 life.earlierRef [life.stateRef]
          [ (worker.ncalls, worker.totalGas) | worker <- states ] @?= [(50, 1000)]
          totalRestarts <$> readIORef life.earlierRef >>= (@?= 1)
          failures <$> events >>= (@?= ["worker 0 crashed (crash 1); restarting (1/3, seed=102)"])
          -- a run that comes to its end says so itself
          stops <$> events >>= (@?= [])

      , testCase "one that always crashes is dead after the last restart, a symbolic one after the first" $
          forM_ [(0, maxWorkerRestarts), (2, maxSymbolicRestarts)] $ \(number, most) -> do
            (life, events) <- mockLife number
            runsRef <- newIORef (0 :: Int)
            deadRef <- newIORef (0 :: Int)
            superviseWorker life
              { conf = life.conf { workers = Just 2, symExec = True }
              , run = \_ -> modifyIORef' runsRef (+ 1) >> crash 5, staysDead = modifyIORef' deadRef (+ 1) }
            readIORef runsRef >>= (@?= most + 1)
            readIORef deadRef >>= (@?= 1)
            worker <- readIORef life.stateRef
            worker.diedOf @?= Just "crash 5"
            stops <$> events >>= (@?= ["Crashed \"crash 5\""])
            length . failures <$> events >>= (@?= most + 1)

      , testCase "a crash while it shortens after the time limit does not hide its end" $ do
          (life, events) <- mockLife 0
          superviseWorker life { timeLimit = Just 0, shrink = crash 7 }
          failures <$> events >>= (@?= ["worker 0 shrink pass crashed: crash 7"])
          stops <$> events >>= (@?= ["TimeLimitReached"])

      , testCase "nor does it when it is killed there" $ do
          (life, events) <- mockLife 0
          result <- try $ superviseWorker life { timeLimit = Just 0, shrink = throwIO ThreadKilled }
          result @?= Left ThreadKilled
          failures <$> events >>= (@?= [])
          stops <$> events >>= (@?= ["TimeLimitReached"])

      , testCase "one that is killed while it works says so once" $ do
          (life, events) <- mockLife 0
          started <- newEmptyMVar
          ended <- newEmptyMVar :: IO (MVar (Either SomeException ()))
          worker <- forkFinally
            (superviseWorker life { run = \_ -> putMVar started () >> threadDelay 60_000_000, shrink = crash 1 }) (putMVar ended)
          takeMVar started
          killThread worker
          end <- timeout 10_000_000 $ takeMVar ended
          fmap isRight end @?= Just True
          stops <$> events >>= (@?= ["Killed \"thread killed\""])
          failures <$> events >>= (@?= [])
      ]

  , testCase "the start files of a worker are done once, however often it restarts" $ do
      replayRef <- newIORef InitialCorpusReplayComplete
      resetInitialCorpusReplayState replayRef 5
      -- worker 1 is a foundry one. It crashes after so many files, or after all of them
      steps <- forM [(1, Nothing), (1, Just 2), (0, Nothing), (0, Just 2), (0, Just 3)] $ \(number, crashAfter) -> do
        (life, _) <- mockLife number
        replayDone <- onceIf True $ markInitialCorpusReplayWorkerComplete replayRef
        isFirstRef <- newIORef True
        let
          work :: WorkerRun -> IO ()
          work given = do
            isFirst <- atomicModifyIORef' isFirstRef (False,)
            forM_ (zip [1 :: Int ..] given.startFiles) $ \(n, (_, readTxs)) -> do
              void readTxs
              when (isFirst && crashAfter == Just n) $ crash n
            unless (null given.startFiles) replayDone
            when isFirst $ crash 0
        superviseWorker life { conf = life.conf { workers = Just 2, cores = [Echidna, Foundry] }, run = work, startFiles = threeFiles, replayDone }
        totalRestarts <$> readIORef life.earlierRef >>= (@?= 1)
        readIORef replayRef
      steps @?= map InitialCorpusReplayIncomplete [4, 3, 2, 1] <> [InitialCorpusReplayComplete]

  , testCase "a worker without start files is not counted" $ do
      replayRef <- newIORef InitialCorpusReplayComplete
      resetInitialCorpusReplayState replayRef 1
      replayDone <- onceIf False $ markInitialCorpusReplayWorkerComplete replayRef
      (life, _) <- mockLife 0
      superviseWorker life { run = \_ -> crash 0, replayDone }
      readIORef replayRef >>= (@?= InitialCorpusReplayIncomplete 1)

  , testCase "when too many workers are dead" $ do
      let
        mixed = [EchidnaDeep, MedusishDeep, Foundry]
        ends cores total = isJust . belowWorkerFloor cores total . Set.fromList
      ends [] 1 [] @?= False
      ends [] 1 [0] @?= True
      map (ends [Echidna] 4) [[0], [0, 1], [0, 1, 2]] @?= [False, False, True]
      map (ends mixed 3) [[], [0], [1], [2]] @?= [False, True, True, True]
      -- the first kind has two of four
      map (ends mixed 4) [[0], [3], [1], [0, 3]] @?= [False, False, True, True]
      -- there never was a foundry worker
      ends mixed 2 [] @?= False
      ends [] 0 [] @?= False
      belowWorkerFloor mixed 4 (Set.singleton 2) @?= Just "no foundry worker is alive"
      belowWorkerFloor [] 4 (Set.fromList [0, 1, 2]) @?= Just "only 1 of 4 fuzz workers are alive"

  , testCase "a campaign goes on after a crash, and ends when a kind of worker is gone" $ keepingHandlers $ do
      (env, vm, dict) <- prepareWith "cores/Cores.sol" 7 "Steps" $ \conf -> conf
        { uiConf = UIConf { maxTime = Nothing, operationMode = NonInteractive None }
        , campaignConf = conf.campaignConf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 200 } }

      -- both workers get all files, and the first that reads this one crashes
      unreadRef <- newIORef True
      told <- atomically $ dupTChan env.eventQueue
      let once = atomicModifyIORef' unreadRef (False,) >>= (`when` crash 1) >> pure Nothing
      (_, states) <- inTime $ runReaderT (ui vm dict [("once", once), ("other", pure Nothing)] Nothing) env
      events <- drain told
      map (.diedOf) states @?= [Nothing, Nothing]
      assertBool "not all calls were made" $ all ((>= 100) . (.ncalls)) states
      stops events @?= ["TestLimitReached", "TestLimitReached"]
      let restarted = filter ("restarting" `isInfixOf`) (failures events)
      length restarted @?= 1
      assertBool (show restarted) $ all ((" crashed (crash 1); restarting (1/3, seed=" <> show (dict.defSeed + 2) <> ")") `isSuffixOf`) restarted
      initialCorpusReplayComplete env.initialCorpusReplayRef >>= (@?= True)
      json <- BL.toStrict <$> encodeCampaign env 1 states
      assertBool "no restarts in the JSON" $ "\"restarts\":1" `BS8.isInfixOf` json

      -- now the first that reads a file crashes at every one of them. The other would go on for hours
      victimRef <- newIORef Nothing
      let
        endless = env { cfg = env.cfg { campaignConf = env.cfg.campaignConf { cores = [Echidna, Medusish], testLimit = 1_000_000_000 } } }
        always = do
          me <- myThreadId
          victim <- atomicModifyIORef' victimRef $ \before -> let now = fromMaybe me before in (Just now, now)
          when (victim == me) $ crash 2
          pure Nothing
      toldAgain <- atomically $ dupTChan endless.eventQueue
      result <- inTime $ try $ runReaderT (ui vm dict [ ("always", always) | _ <- [0 .. maxWorkerRestarts] ] Nothing) endless
      case result of
        Right _ -> assertFailure "the campaign went on"
        Left (CampaignAbortedException why) -> assertBool why $ why `elem` ["no echidna worker is alive", "no medusish worker is alive"]
      after <- drain toldAgain
      map (takeWhile (/= ' ')) (sort $ stops after) @?= ["Crashed", "Killed"]
      length (filter ("FATAL: stopping campaign: " `isPrefixOf`) $ failures after) @?= 1

  , testCase "a thread beside the workers can end the campaign, and is ended with it" $ keepingHandlers $ do
      (env, vm, dict) <- prepareWith "cores/Cores.sol" 7 "Steps" $ \conf -> conf
        { uiConf = UIConf { maxTime = Nothing, operationMode = NonInteractive None }
        , campaignConf = conf.campaignConf { cores = [Echidna], workers = Just 1, testLimit = 1_000_000_000 } }
      told <- atomically $ dupTChan env.eventQueue
      startedVar <- newEmptyMVar
      -- as a thread that confirms failures does when there were too many errors
      beside <- forkIO $ do
        takeMVar startedVar
        abort <- readIORef env.abortCampaign
        abort "a reason"
      let files = [("first", Nothing <$ putMVar startedVar ())]
      result <- inTime $ try $ runReaderT (campaign env (killThread beside) vm dict files Nothing) env
      void result @?= Left (CampaignAbortedException "a reason")
      events <- drain told
      filter ("FATAL" `isPrefixOf`) (failures events) @?= ["FATAL: stopping campaign: a reason"]
      map (takeWhile (/= ' ')) (stops events) @?= ["Killed"]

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
  hour = restartRefillSec
  threeFiles = [ (file, pure Nothing) | file <- ["a", "b", "c"] ] :: [StartFile]
  inTime act = timeout 120_000_000 act >>= maybe (assertFailure "the campaign hangs") pure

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

-- | A fuzz worker that crashes after each of these numbers of seconds and then ends
-- well: whether it came so far, and how much of the budget was gone at each restart.
refilling :: [Word64] -> IO (Bool, [Int])
refilling healthy = do
  nowRef <- newIORef 0
  leftRef <- newIORef healthy
  spentRef <- newIORef []
  result <- runSupervisedBudget (budgetOf FuzzWorker) (readIORef nowRef)
    (\n -> readIORef leftRef >>= \case
      [] -> pure ()
      seconds : rest -> do
        writeIORef leftRef rest
        modifyIORef' nowRef (+ seconds * 1_000_000_000)
        crash n)
    (\restart _ -> modifyIORef' spentRef (restart.spent :))
  (isRight result,) . reverse <$> readIORef spentRef

-- | One of two workers in a campaign with seed 100 and 50 calls for each, which does
-- nothing. And what it has said.
mockLife :: Int -> IO (WorkerLife, IO [CampaignEvent])
mockLife workerId = do
  eventsRef <- newIORef []
  stateRef <- newIORef initialWorkerState
  earlierRef <- newIORef Map.empty
  let life = WorkerLife
        { conf = defaultConfig.campaignConf { cores = [Echidna], workers = Just 2, symExec = False }
        , workerId, seed = 100, testLimit = 50, startFiles = [], timeLimit = Nothing, stateRef, earlierRef
        , run = \_ -> pure (), shrink = pure (), resetMachine = pure (), replayDone = pure (), staysDead = pure ()
        , clock = pure 0, describe = show, emit = \event -> modifyIORef' eventsRef (event :) }
  pure (life, reverse <$> readIORef eventsRef)

stops, failures :: [CampaignEvent] -> [String]
stops events = [ show why | WorkerEvent _ _ (WorkerStopped why) <- events ]
failures events = [ text | Failure text <- events ]

-- | The events in this channel, without their times.
drain :: TChan (time, CampaignEvent) -> IO [CampaignEvent]
drain channel = atomically (tryReadTChan channel) >>= \case
  Nothing -> pure []
  Just (_, event) -> (event :) <$> drain channel

-- | A campaign without the interactive UI takes SIGINT and SIGTERM for itself. Give them
-- back, or the tests could not be stopped any more.
keepingHandlers :: IO a -> IO a
keepingHandlers act = do
  before <- forM [2, 15] $ \signal -> (signal,) <$> setHandler signal Nothing
  forM_ before $ uncurry setHandler
  act `finally` forM_ before (uncurry setHandler)
