-- | The threads beside the workers of a campaign with other cores than Echidna's. They let
-- hevm run what waits for it, and make the sequences of failed tests shorter. At the end
-- of the campaign the workers help them.
-- The attempts run in evm2; what a test gets as its sequence hevm has seen fail.
module Echidna.Shorten
  ( withThreads
  , runWaiting
  , markWorkerFinished
  , allFuzzersDone
  , waitUntilDoneFor
  , waitUntilDoneWith
  , Deadline
  , deadlineIn
  , beforeDeadline
  , claimTest
  , releaseTest
  , withClaim
  , replaceUnfinished
  , MissedWake(..)
  , firstStage
  , candidate
  ) where

import Control.Concurrent (forkIO, killThread, newMVar, threadDelay)
import Control.Concurrent.QSem (signalQSem, waitQSem)
import Control.Concurrent.STM
import Control.Monad (foldM, forM, forM_, forever, unless, when)
import Control.Monad.Random.Strict (runRandT)
import Control.Monad.Reader (liftIO, runReaderT)
import Data.Hashable (hash)
import Data.IORef (IORef, atomicModifyIORef', newIORef, readIORef)
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isJust, isNothing)
import Data.Sequence (Seq(..))
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Random (mkStdGen)
import System.Timeout (timeout)
import UnliftIO.Exception (Exception(..), SomeException, bracket, bracket_, finally, mask, onException, tryAny)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Errors (noteUnexpectedError)
import Echidna.Evm2 (Evm2Error, dropMachine)
import Echidna.HevmQueue (bumpWake, hasWaiting, isShortenedLater, modifyTestRef, modifyTestRefs)
import Echidna.Minimize.Replay (execFast, newQueriesWithFFI, privateEnv)
import Echidna.Onchain (showError)
import Echidna.Shrink (removeReverts, replaceByNoCall, shrinkTestWith, tidy)
import Echidna.Test (checkETest, compactVMForReport, getResultFromVM)
import Echidna.Types (ExecException)
import Echidna.Types.Campaign (CampaignConf(..), getNFuzzWorkers)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.HevmQueue
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestValue(..), didFail)
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Unconfirmed (Dispute(..), askHevm, keepFirst)
import Echidna.Worker (pushCampaignEvent)

-- | The environment for a campaign with these threads, and what ends them. It is
-- the same as before without other cores or evm2, and in a 'deterministic' campaign: the worker
-- confirms and shortens its failures itself then, always at the same place. Two threads: a failure
-- that hevm looks at for a minute does not hold up the others. More would take
-- more memory. Only one of them shortens, until the workers help, see 'waitUntilDoneFor'.
withThreads :: Env -> VM Concrete -> IO (Env, IO ())
withThreads env0 vm
  | conf.deterministic || isNothing env0.evm2 || all (== Echidna) conf.cores = pure (env0, pure ())
  | otherwise = do
      queue <- newHevmQueue
      let env = env0 { hevmQueue = Just queue }
      threads <- forM [False, True] $ forkIO . work env queue
      pure (env, mapM_ killThread threads)
  where
  conf = env0.cfg.campaignConf
  work env queue shortens = forever $ do
    seen <- readTVarIO queue.wake
    did <- workOnce shortens env vm queue
    unless did $ do
      tripped <- waitForWork shortens queue seen
      when tripped $ checkTripwire env queue seen $ canShorten env queue

-- | Wait until this says that there is news. 'True' when there was none for 'tripwireMicros'. The
-- timer is a thread, because 'registerDelay' needs the threaded RTS. It ends with the wait.
waitOrTrip :: HevmQueue -> STM Bool -> IO Bool
waitOrTrip queue news = do
  timed <- newTVarIO False
  bracket (forkIO $ threadDelay queue.tripwireMicros >> atomically (writeTVar timed True)) killThread $ \_ ->
    atomically $ news >>= \case
      True -> pure False
      False -> True <$ (readTVar timed >>= check)

-- | Wait until something waits for hevm. A thread that shortens also goes on when 'wake' is
-- not this number any more. It has to be read before the thread looks for work: what comes
-- while it looks is not missed then. 'True' when only the time was up, see 'checkTripwire'.
waitForWork :: Bool -> HevmQueue -> Word64 -> IO Bool
waitForWork shortens queue seen
  -- 'waiting' tells all that this thread has to know
  | not shortens = atomically $ False <$ (readTVar queue.waiting >>= check . not . null)
  | otherwise = waitOrTrip queue $ do
      some <- not . null <$> readTVar queue.waiting
      now <- readTVar queue.wake
      pure $ some || now /= seen

-- | Something that ends a wait changed, and 'wake' did not go up: a mistake in Echidna.
data MissedWake = MissedWake
  deriving (Eq, Show)

instance Exception MissedWake where
  displayException MissedWake = "a thread waited for a change that nobody told it"

-- | For a thread that waited until the time was up, with the number of 'wake' from before its last
-- look: count a mistake if this says that there is something to do now. Whoever makes a change
-- lets 'wake' go up after it, so the number is read last.
checkTripwire :: Env -> HevmQueue -> Word64 -> IO Bool -> IO ()
checkTripwire env queue seen look = do
  found <- look
  now <- readTVarIO queue.wake
  when (found && now == seen) $ do
    firstForWake <- atomically $ do
      modifyTVar' queue.tripwires (+ 1)
      prev <- readTVar queue.lastTripwireWake
      if prev == Just seen
        then pure False
        else True <$ writeTVar queue.lastTripwireWake (Just seen)
    when firstForWake $
      noteUnexpectedError env "shorten wake tripwire" $ toException MissedWake

-- | Let hevm run the next thing that waits for it. When nothing does, make one attempt to
-- shorten a sequence, if this thread does that. 'False' when there was nothing to do.
workOnce :: Bool -> Env -> VM Concrete -> HevmQueue -> IO Bool
workOnce shortens env vm queue = do
  ran <- runWaiting env queue
  if ran || not shortens then pure ran else shortenOne env vm queue

underWayIn :: HevmQueue -> IO a -> IO a
underWayIn queue = bracket_ (change 1) (change (-1))
  where change n = atomically $ modifyTVar' queue.underWay (+ n)

-- | Run a whole sequence in hevm, when not too many others do.
withHevmSlot :: HevmQueue -> IO a -> IO a
withHevmSlot queue = bracket_ (waitQSem queue.hevmSlots) (signalQSem queue.hevmSlots)

-- | 'False' when nothing waits. What is interrupted waits again, before all others.
runWaiting :: Env -> HevmQueue -> IO Bool
runWaiting env queue = do
  nothing <- null <$> readTVarIO queue.waiting
  -- first the slot: what nobody can run yet stays in the queue
  if nothing then pure False else withHevmSlot queue $ mask $ \restore -> do
    -- masked: nothing may fall between the counts and what takes them back
    next <- atomically $ readTVar queue.waiting >>= \case
      Empty -> pure Nothing
      job :<| rest -> do
        writeTVar queue.waiting rest
        -- in the same step, so that nobody thinks that all is done
        count 1
        pure (Just job)
    case next of
      Nothing -> pure False
      Just job -> do
        restore (tryAny job >>= either (noteFailed env "hevm confirmation failed") pure)
          `onException` atomically (modifyTVar' queue.waiting (job :<|) >> ended)
        True <$ atomically ended
  where
  ended = count (-1) >> bumpWake queue
  count n = modifyTVar' queue.underWay (+ n) >> modifyTVar' queue.confirming (+ n)

-- | Tell that something here failed, and go on. 'noteUnexpectedError' throws an 'Evm2Error' again,
-- for those who start a worker again. Nobody does that with the threads beside the workers: the
-- first one would end them, and no failure would be confirmed any more.
noteFailed :: Env -> String -> SomeException -> IO ()
noteFailed env place e
  | isJust (fromException @Evm2Error e) || isJust (fromException @ExecException e) =
      pushCampaignEvent env $ Failure $ place <> ": " <> showError env e
  | otherwise = noteUnexpectedError env place e

-- | This fuzz worker does not fuzz any more, or stays dead. The time to shorten begins for all
-- with the last one.
markWorkerFinished :: Env -> Int -> IO ()
markWorkerFinished env workerId = forM_ env.hevmQueue $ \queue ->
  atomically $ modifyTVar' queue.finished (Set.insert workerId) >> bumpWake queue

-- | Whether no worker fuzzes any more. Always so without a queue.
allFuzzersDone :: Env -> IO Bool
allFuzzersDone env = case env.hevmQueue of
  Nothing -> pure True
  Just queue -> atomically $ allFinished env queue

allFinished :: Env -> HevmQueue -> STM Bool
allFinished env queue = (>= getNFuzzWorkers env.cfg.campaignConf) . Set.size <$> readTVar queue.finished

-- | When to stop, on the clock of 'getMonotonicTimeNSec'. Nothing: never.
type Deadline = Maybe Word64

-- | In so many seconds. Without a number, or with one below 1, there is no deadline.
deadlineIn :: Maybe Int -> IO Deadline
deadlineIn = \case
  Just seconds | seconds > 0 -> Just . (+ fromIntegral seconds * 1_000_000_000) <$> getMonotonicTimeNSec
  _ -> pure Nothing

-- | What is left until then in microseconds, as 'timeout' takes it: negative when there is
-- no deadline, 0 when it has passed.
microsLeft :: Deadline -> IO Int
microsLeft Nothing = pure (-1)
microsLeft (Just end) = do
  now <- getMonotonicTimeNSec
  pure $ if now >= end then 0 else fromIntegral ((end - now) `div` 1_000) + 1

-- | 'Nothing' when the deadline came first.
beforeDeadline :: Deadline -> IO a -> IO (Maybe a)
beforeDeadline deadline act = microsLeft deadline >>= (`timeout` act)

-- | 'waitUntilDoneFor' when no worker fuzzes any more.
waitUntilDoneWith :: Maybe Int -> Env -> VM Concrete -> IO ShrinkSummary
waitUntilDoneWith limit env vm = do
  mapM_ (markWorkerFinished env) [0 .. getNFuzzWorkers env.cfg.campaignConf - 1]
  waitUntilDoneFor 0 limit env vm

-- | For a worker that does not fuzz any more: the campaign ends when the last one does, and
-- until then hevm has to see every failure and the sequences have to be short. So it helps.
--
-- First with what waits for hevm, however long that takes: a failure must not get lost. Then
-- it shortens, for so many seconds at most. While others still fuzz, it only leaves after
-- them. Once all have stopped, they have the same deadline, and at that the failed tests keep
-- the sequences that hevm has confirmed and count as done.
waitUntilDoneFor :: Int -> Maybe Int -> Env -> VM Concrete -> IO ShrinkSummary
waitUntilDoneFor workerId limit campaignEnv vm = do
  markWorkerFinished campaignEnv workerId
  case campaignEnv.hevmQueue of
    Nothing -> summarise campaignEnv
    Just queue -> withOwnReplayer campaignEnv $ \env -> do
      confirmAll env queue
      deadlineIn limit >>= help env queue
  where
  help env queue ownDeadline = do
    -- before anything is looked at, see 'waitForWork'
    seen <- readTVarIO queue.wake
    -- another worker can have found a failure since
    ran <- runWaiting env queue
    if ran then help env queue ownDeadline else do
      done <- allDone env
      reached <- any (.timedOut) <$> recordedSummary env
      -- an echidna worker that was just shrinking its test opens it again after the deadline
      allShort <- null <$> unfinishedTests env
      if | done, not reached || allShort -> summarise env
         | reached -> stop env queue
         | otherwise -> do
             -- asked again each time: the last of the others can have stopped since
             lastOnes <- allFuzzersDone env
             deadline <- if lastOnes then sharedDeadline queue else pure ownDeadline
             left <- microsLeft deadline
             if | left /= 0 -> do
                    did <- beforeDeadline deadline $ shortenOne env vm queue
                    -- other threads have what is left
                    when (did == Just False) $ do
                      tripped <- beforeDeadline deadline $ waitForNews env queue seen lastOnes
                      when (tripped == Just True) $ checkTripwire env queue seen $ canGoOn env queue
                    help env queue ownDeadline
                | lastOnes -> stop env queue
                | otherwise -> summarise env

  -- until something waits for hevm, 'wake' goes up, or the last worker stops fuzzing: then
  -- there is another deadline. 'True' when only the time was up
  waitForNews env queue seen lastOnes = waitOrTrip queue $ do
    some <- not . null <$> readTVar queue.waiting
    now <- readTVar queue.wake
    allStopped <- allFinished env queue
    pure $ some || now /= seen || allStopped /= lastOnes

  -- whether 'help' would do anything else now than wait
  canGoOn env queue = do
    done <- allDone env
    reached <- any (.timedOut) <$> recordedSummary env
    if done || reached then pure True else canShorten env queue

  -- other threads can still be at a failure, and the campaign must not end before them
  stop env queue = confirmAll env queue >> stopShortening env queue

  -- that of the first worker that asks for it
  sharedDeadline queue = do
    new <- deadlineIn limit
    atomically $ readTVar queue.campaignDeadline >>= \case
      Just known -> pure known
      Nothing -> new <$ writeTVar queue.campaignDeadline (Just new)

-- | Help hevm until nothing waits for it. Nothing ends this early.
confirmAll :: Env -> HevmQueue -> IO ()
confirmAll env queue = do
  ran <- runWaiting env queue
  more <- if ran then pure True else atomically $ do
    nothing <- null <$> readTVar queue.waiting
    others <- readTVar queue.confirming
    -- other threads are at the last ones, and after these more can wait
    when (nothing && others > 0) retry
    pure $ not nothing
  when more $ confirmAll env queue

-- | With a machine for replays that no other thread uses. They would take turns at a common
-- one, and send it another state for every call.
withOwnReplayer :: Env -> (Env -> IO a) -> IO a
withOwnReplayer env act = case env.evm2 of
  Nothing -> act env
  Just evm2 -> do
    machine <- newIORef Nothing
    replayer <- newMVar machine
    act env { evm2 = Just (evm2 { replayer } :: Evm2) } `finally` dropMachine machine

allDone :: Env -> IO Bool
allDone env = do
  waits <- hasWaiting env
  left <- toShorten env
  pure $ not waits && null left

recordedSummary :: Env -> IO (Maybe ShrinkSummary)
recordedSummary env = maybe (pure Nothing) (readIORef . (.shrinkSummary)) env.hevmQueue

-- | How it ended: what was written down at the deadline, else how the tests are now.
summarise :: Env -> IO ShrinkSummary
summarise env = recordedSummary env >>= maybe fromTests pure
  where
  fromTests = do
    total <- length . filter didFail <$> traverse readIORef env.testRefs
    unfinished <- length <$> unfinishedTests env
    pure ShrinkSummary { shortened = total - unfinished, total, timedOut = False }

-- | The tries of each failed test that could still get shorter, whoever does it.
unfinishedTests :: Env -> IO [Int]
unfinishedTests env = do
  tests <- traverse readIORef env.testRefs
  pure [ tries | Large tries <- (.state) <$> tests, hasTriesLeft env tries ]

-- | The deadline is over: no sequence gets shorter any more. Several workers can come here.
-- When all sequences were short already, there is nothing to report about it.
stopShortening :: Env -> HevmQueue -> IO ShrinkSummary
stopShortening env queue = do
  -- sleeping threads wake up after all of this: then they see that it is over, and how it ended
  modifyTestRefs env close $ \hadTriesLeft -> do
    failed <- length . filter didFail <$> traverse readIORef env.testRefs
    -- by their places: an echidna worker that is just shrinking its test opens it again,
    -- and then it is cut a second time
    let cut = Set.fromList [ place | (place, True) <- zip [0 ..] hadTriesLeft ]
    lost <- atomicModifyIORef' queue.cutShort $ \before -> let now = before <> cut in (now, Set.size now)
    when (lost > 0) $ atomicModifyIORef' queue.shrinkSummary $ \before ->
      -- another worker may have been faster with higher numbers
      let now = case before of
            Nothing -> summary failed lost
            Just other -> summary (max failed other.total) (max lost (other.total - other.shortened))
      in (Just now, ())
  summarise env
  where
  close :: EchidnaTest -> (EchidnaTest, Bool)
  close test = case test.state of
    Large tries -> (test { state = Solved } :: EchidnaTest, hasTriesLeft env tries)
    _ -> (test, False)
  summary total lost = ShrinkSummary { shortened = total - lost, total, timedOut = True }

-- | The failed tests whose sequences can still get shorter, with their places.
toShorten :: Env -> IO [(Int, IORef EchidnaTest, EchidnaTest, Int)]
toShorten env = fmap catMaybes $ forM (zip [0 ..] env.testRefs) $ \(place, ref) -> do
  test <- readIORef ref
  pure $ case test.state of
    Large tries | hasTriesLeft env tries, isShortenedLater env test -> Just (place, ref, test, tries)
    _ -> Nothing

-- | Whether 'shortenOne' would find a test that no other thread has.
canShorten :: Env -> HevmQueue -> IO Bool
canShorten env queue = do
  tests <- toShorten env
  taken <- readTVarIO queue.claimed
  pure $ or [ place `Set.notMember` taken | (place, _, _, _) <- tests ]

hasTriesLeft :: Env -> Int -> Bool
hasTriesLeft env tries = tries < env.cfg.campaignConf.shrinkLimit

-- | Take the first of these tests that no other thread has. 'Nothing' when there is none.
claimTest :: HevmQueue -> [Int] -> IO (Maybe Int)
claimTest queue places = atomically $ do
  taken <- readTVar queue.claimed
  case filter (`Set.notMember` taken) places of
    [] -> pure Nothing
    place : _ -> do
      writeTVar queue.claimed $! Set.insert place taken
      pure (Just place)

-- | Another thread can have this test now. What changed in it was written before, so those
-- that wait see that too.
releaseTest :: HevmQueue -> Int -> IO ()
releaseTest queue place = atomically $ modifyTVar' queue.claimed (Set.delete place) >> bumpWake queue

-- | Do something with the test that 'claimTest' gives. However it ends, others can have the
-- test again after it.
withClaim :: HevmQueue -> [Int] -> (Maybe Int -> IO a) -> IO a
withClaim queue places = bracket (claimTest queue places) (mapM_ (releaseTest queue))

-- | Change a failed test, unless its sequence is final. An attempt can end after the
-- deadline, and must not open again what 'stopShortening' has closed.
replaceUnfinished :: Env -> IORef EchidnaTest -> EchidnaTest -> IO ()
replaceUnfinished env ref after = modifyTestRef env ref $ \now -> case now.state of
  Large _ | now.workerId == after.workerId -> (after, ())
  _ -> (now, ())

-- | One attempt for the test that had the fewest, of those that no other thread has.
-- 'False' when there is none, and then nobody is woken: threads without work would keep each
-- other awake. Else 'releaseTest' does it at the end, after the last change of test and counts.
shortenOne :: Env -> VM Concrete -> HevmQueue -> IO Bool
shortenOne env vm queue = do
  tests <- sortOn (\(_, _, _, tries) -> tries) <$> toShorten env
  withClaim queue [ place | (place, _, _, _) <- tests ] $ \case
    Nothing -> pure False
    Just claimed -> do
      -- again: before the claim another thread may have gone on with it, or come to its end
      now <- find (\(place, _, _, _) -> place == claimed) <$> toShorten env
      forM_ now $ underWayIn queue . shorten
      pure True
  where
  shorten (place, ref, test, tries) = do
    let begin = Shortening { txs = test.reproducer, stage = Reverts, random = mkStdGen $ hash (env.cfg.campaignConf.seed, show test.testType) }
    now <- Map.findWithDefault begin place <$> readIORef queue.shortening
    tryAny (attempt env vm test now) >>= \case
      Left e -> do
        finish ref test
        noteFailed env "shortening failed" e
      Right (next, simplest) -> do
        let ends = simplest || not (hasTriesLeft env (tries + 1))
        changeShortening $ Map.insert place next
        -- hevm looks at it when the big steps are done, and at the end
        if ends || next.stage == AtRandom && now.stage /= AtRandom
          then settle ref test next (if ends then Solved else Large (tries + 1))
          else replaceUnfinished env ref (test { state = Large (tries + 1) } :: EchidnaTest)
        when ends $ changeShortening $ Map.delete place
  -- other threads change the places of other tests at the same time
  changeShortening change = atomicModifyIORef' queue.shortening $ \before -> (change before, ())
  finish ref test = replaceUnfinished env ref (test { state = Solved } :: EchidnaTest)
  settle ref test next state
    | next.txs == test.reproducer = replaceUnfinished env ref (test { state } :: EchidnaTest)
    | otherwise = do
        (hevm, answer) <- withHevmSlot queue $ askHevm env vm next.txs $ \end -> (end,) <$> checkETest test end
        case answer of
          Right (end, (value@(BoolValue False), vm')) -> replaceUnfinished env ref (test
            { state, reproducer = next.txs, value, vm = Just (compactVMForReport end), result = getResultFromVM vm' } :: EchidnaTest)
          _ -> do
            finish ref test
            -- the longer sequence did fail in hevm, only this one does not
            case env.evm2 of
              Nothing -> pure ()
              Just evm2 -> keepFirst env evm2 Dispute
                { cause = "hevm does not confirm the shorter sequence for " <> show test.testType
                , says = ["evm2: it fails", "hevm: " <> either id (show . fst . snd) answer], vm0 = vm, txs = next.txs, hevm, fast = Nothing }

-- | Where the shortening begins once the reverted calls are gone.
firstStage :: [Tx] -> Stage
firstStage txs = Groups (max 1 (before `div` 2)) before
  where before = length txs - 1

-- | The next shorter sequence to try, and where to go on after it. 'Nothing'
-- when all groups and all single calls had their turn.
candidate :: [Tx] -> Stage -> Maybe ([Tx], Stage)
candidate txs = \case
  Groups size end
    | end <= 0, size > 1 -> candidate txs $ Groups (size `div` 2) before
    | end <= 0 -> candidate txs $ Singles before
    | all ((== NoCall) . (.call)) group -> candidate txs $ Groups size begin
    | otherwise -> Just (tidy $ front <> (replaceByNoCall <$> group) <> back, Groups size begin)
    where
    begin = max 0 (end - size)
    (front, rest) = splitAt begin txs
    (group, back) = splitAt (end - begin) rest
  Singles end
    | end <= 0 -> Nothing
    | otherwise -> Just (take (end - 1) txs <> drop end txs, Singles (end - 1))
  _ -> Nothing
  where before = length txs - 1

-- | One attempt to make the sequence shorter or simpler, and whether it cannot
-- get any simpler.
attempt :: Env -> VM Concrete -> EchidnaTest -> Shortening -> IO (Shortening, Bool)
attempt env vm test now = do
  private <- privateEnv env
  queries <- newQueriesWithFFI
  let run v tx = liftIO $ execFast env.evm2 private queries v tx
      try shorter next = do
        end <- foldM (\v tx -> snd <$> run v tx) vm shorter
        (value, _) <- runReaderT (checkETest test end) env
        let txs = if value == BoolValue False then shorter else now.txs
        pure (now { txs, stage = next txs }, False)
  case now.stage of
    Reverts -> do
      shorter <- tidy <$> removeReverts run vm now.txs
      try shorter firstStage
    AtRandom -> atRandom run
    stage -> case candidate now.txs stage of
      Just (shorter, next) -> try shorter (const next)
      Nothing -> atRandom run
  where
  atRandom run = do
    (found, random) <- runRandT (runReaderT (shrinkTestWith run vm test { state = Large 0, reproducer = now.txs }) env) now.random
    pure (Shortening { txs = maybe now.txs (.reproducer) found, stage = AtRandom, random }, ((.state) <$> found) == Just Solved)
