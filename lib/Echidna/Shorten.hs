-- | The threads beside the workers of a campaign with other cores than Echidna's. They let
-- hevm run what waits for it, and make the sequences of failed tests shorter. At the end
-- of the campaign the workers help them.
-- The attempts run in evm2; what a test gets as its sequence hevm has seen fail.
module Echidna.Shorten
  ( withThreads
  , runWaiting
  , waitUntilDone
  , waitUntilDoneWith
  , waitUntilDoneBy
  , Deadline
  , deadlineIn
  , beforeDeadline
  , defaultShrinkTimeoutSec
  , claimTest
  , releaseTest
  , withClaim
  , replaceUnfinished
  , firstStage
  , candidate
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Monad (foldM, forM, forM_, forever, unless, void, when)
import Control.Monad.Random.Strict (runRandT)
import Control.Monad.Reader (liftIO, runReaderT)
import Data.Hashable (hash)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (find, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isNothing)
import Data.Sequence (Seq(..))
import Data.Set qualified as Set
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import System.Random (mkStdGen)
import System.Timeout (timeout)
import UnliftIO.Exception (bracket, bracket_, finally, mask, tryAny)

import EVM.Types (VM, VMType(Concrete))

import Echidna.HevmQueue (hasWaiting, isShortenedLater)
import Echidna.Minimize.Replay (execFast, newQueriesWithFFI, privateEnv)
import Echidna.Onchain (showError)
import Echidna.Shrink (removeReverts, replaceByNoCall, shrinkTestWith, tidy)
import Echidna.Test (checkETest, compactVMForReport, getResultFromVM)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.HevmQueue
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestValue(..), didFail)
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Unconfirmed (Dispute(..), askHevm, keepFirst)
import Echidna.Worker (pushCampaignEvent)

-- | The environment for a campaign with these threads, and what ends them. It is
-- the same as before without other cores or evm2. Two threads: a failure
-- that hevm looks at for a minute does not hold up the others. More would take
-- more memory. Only one of them shortens, until the workers help, see 'waitUntilDoneBy'.
withThreads :: Env -> VM Concrete -> IO (Env, IO ())
withThreads env0 vm
  | isNothing env0.evm2 || all (== Echidna) env0.cfg.campaignConf.cores = pure (env0, pure ())
  | otherwise = do
      queue <- newHevmQueue
      let env = env0 { hevmQueue = Just queue }
      threads <- forM [False, True] $ forkIO . work env queue
      pure (env, mapM_ killThread threads)
  where
  work env queue shortens = forever $ do
    did <- workOnce shortens env vm queue
    unless did $ threadDelay 100_000

-- | Let hevm run the next thing that waits for it. When nothing does, make one attempt to
-- shorten a sequence, if this thread does that. 'False' when there was nothing to do.
workOnce :: Bool -> Env -> VM Concrete -> HevmQueue -> IO Bool
workOnce shortens env vm queue = do
  ran <- runWaiting env queue
  if ran || not shortens then pure ran else shortenOne env vm queue

underWayIn :: HevmQueue -> IO a -> IO a
underWayIn queue = bracket_ (change 1) (change (-1))
  where change n = atomically $ modifyTVar' queue.underWay (+ n)

-- | 'False' when nothing waits.
runWaiting :: Env -> HevmQueue -> IO Bool
-- masked: the deadline of a worker must not fall between the count and what takes it back
runWaiting env queue = mask $ \restore -> do
  next <- atomically $ readTVar queue.waiting >>= \case
    Empty -> pure Nothing
    job :<| rest -> do
      writeTVar queue.waiting rest
      -- in the same step, so that nobody thinks that all is done
      modifyTVar' queue.underWay (+ 1)
      pure (Just job)
  case next of
    Nothing -> pure False
    Just job -> True <$ restore (tryAny job >>= either complain pure) `finally` atomically (modifyTVar' queue.underWay (subtract 1))
  where complain e = pushCampaignEvent env $ Failure $ "hevm could not check a sequence: " <> showError env e

-- | For a worker that ends: the campaign ends when the last one does, and until
-- then hevm has to see every failure and the sequences have to be short. It only waits,
-- without a deadline.
waitUntilDone :: Env -> IO ()
waitUntilDone env = do
  done <- allDone env
  unless done $ threadDelay 100_000 >> waitUntilDone env

-- | The same for a worker that helps, for so many seconds at most. Without a number, or
-- with one below 1, there is no deadline.
waitUntilDoneWith :: Maybe Int -> Env -> VM Concrete -> IO ShrinkSummary
waitUntilDoneWith seconds env vm = deadlineIn seconds >>= \deadline -> waitUntilDoneBy deadline env vm

-- | When to stop, on the clock of 'getMonotonicTimeNSec'. Nothing: never.
type Deadline = Maybe Word64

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

-- | Help until nothing waits for hevm and all sequences are short, or until the deadline.
-- Then the failed tests keep the sequences that hevm has confirmed, and count as done: the
-- deadline of the first worker that reaches it is that of all others.
waitUntilDoneBy :: Deadline -> Env -> VM Concrete -> IO ShrinkSummary
waitUntilDoneBy deadline env vm = do
  done <- allDone env
  left <- microsLeft deadline
  reached <- any (.timedOut) <$> recordedSummary env
  -- those of echidna workers too: nobody waits for them, but at the deadline they are cut as well
  allShort <- null <$> unfinishedTests env
  if | done, left /= 0 || allShort -> summarise env
     | reached || left == 0 -> stopShortening env
     | otherwise -> do
         helped <- maybe (pure $ Just False) (beforeDeadline deadline . workOnce True env vm) env.hevmQueue
         case helped of
           -- what it was at has left the queue, so the next look would find that all is done
           Nothing -> stopShortening env
           Just did -> do
             unless did $ void $ beforeDeadline deadline $ threadDelay 100_000
             waitUntilDoneBy deadline env vm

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

-- | The deadline is over: no sequence gets shorter any more. Several workers can come here,
-- and hevm can confirm another failure between two of them.
stopShortening :: Env -> IO ShrinkSummary
stopShortening env = do
  cut <- fmap catMaybes $ forM (zip [0 ..] env.testRefs) $ \(place, ref) ->
    atomicModifyIORef' ref $ \test -> case test.state of
      Large tries -> (test { state = Solved } :: EchidnaTest, if hasTriesLeft env tries then Just place else Nothing)
      _ -> (test, Nothing)
  failed <- length . filter didFail <$> traverse readIORef env.testRefs
  let summary total lost = ShrinkSummary { shortened = total - lost, total, timedOut = True }
  case env.hevmQueue of
    Nothing -> pure $ summary failed (length cut)
    Just queue -> do
      -- by their places: an echidna worker that is just shrinking its test opens it again,
      -- and then it is cut a second time
      lost <- atomicModifyIORef' queue.cutShort $ \before -> let now = before <> Set.fromList cut in (now, Set.size now)
      atomicModifyIORef' queue.shrinkSummary $ \before ->
        -- another worker may have been faster with higher numbers
        let now = case before of
              Nothing -> summary failed lost
              Just other -> summary (max failed other.total) (max lost (other.total - other.shortened))
        in (Just now, now)

-- | The failed tests whose sequences can still get shorter, with their places.
toShorten :: Env -> IO [(Int, IORef EchidnaTest, EchidnaTest, Int)]
toShorten env = fmap catMaybes $ forM (zip [0 ..] env.testRefs) $ \(place, ref) -> do
  test <- readIORef ref
  pure $ case test.state of
    Large tries | hasTriesLeft env tries, isShortenedLater env test -> Just (place, ref, test, tries)
    _ -> Nothing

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

releaseTest :: HevmQueue -> Int -> IO ()
releaseTest queue place = atomically $ modifyTVar' queue.claimed (Set.delete place)

-- | Do something with the test that 'claimTest' gives. However it ends, others can have the
-- test again after it.
withClaim :: HevmQueue -> [Int] -> (Maybe Int -> IO a) -> IO a
withClaim queue places = bracket (claimTest queue places) (mapM_ (releaseTest queue))

-- | Change a failed test, unless its sequence is final. An attempt can end after the
-- deadline, and must not open again what 'stopShortening' has closed.
replaceUnfinished :: IORef EchidnaTest -> EchidnaTest -> IO ()
replaceUnfinished ref after = atomicModifyIORef' ref $ \now -> case now.state of
  Large _ | now.workerId == after.workerId -> (after, ())
  _ -> (now, ())

-- | One attempt for the test that had the fewest, of those that no other thread has.
-- 'False' when there is none.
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
        pushCampaignEvent env $ Failure $ "a failing sequence stays as long as it is: " <> showError env e
        finish ref test
      Right (next, simplest) -> do
        let ends = simplest || not (hasTriesLeft env (tries + 1))
        changeShortening $ Map.insert place next
        -- hevm looks at it when the big steps are done, and at the end
        if ends || next.stage == AtRandom && now.stage /= AtRandom
          then settle ref test next (if ends then Solved else Large (tries + 1))
          else replaceUnfinished ref (test { state = Large (tries + 1) } :: EchidnaTest)
        when ends $ changeShortening $ Map.delete place
  -- other threads change the places of other tests at the same time
  changeShortening change = atomicModifyIORef' queue.shortening $ \before -> (change before, ())
  finish ref test = replaceUnfinished ref (test { state = Solved } :: EchidnaTest)
  settle ref test next state
    | next.txs == test.reproducer = replaceUnfinished ref (test { state } :: EchidnaTest)
    | otherwise = do
        (hevm, answer) <- askHevm env vm next.txs $ \end -> (end,) <$> checkETest test end
        case answer of
          Right (end, (value@(BoolValue False), vm')) -> replaceUnfinished ref (test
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
