-- | The threads beside the workers of a campaign with foundry or echidna-deep workers. They let
-- hevm run what waits for it, and make the sequences of failed tests shorter.
-- The attempts run in evm2; what a test gets as its sequence hevm has seen fail.
module Echidna.Shorten
  ( withThreads
  , runWaiting
  , waitUntilDone
  , firstStage
  , candidate
  ) where

import Control.Concurrent (forkIO, killThread, threadDelay)
import Control.Concurrent.STM
import Control.Monad (foldM, forM, forever, unless, void, when)
import Control.Monad.Random.Strict (runRandT)
import Control.Monad.Reader (liftIO, runReaderT)
import Data.Hashable (hash)
import Data.IORef (IORef, modifyIORef', readIORef)
import Data.List (minimumBy)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, isNothing)
import Data.Ord (comparing)
import Data.Sequence (Seq(..))
import System.Random (mkStdGen)
import UnliftIO.Exception (finally, tryAny)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Execution (replaceTest)
import Echidna.HevmQueue (hasWaiting, isShortenedLater)
import Echidna.Minimize.Replay (execFast, newQueriesWithFFI, privateEnv)
import Echidna.Onchain (showError)
import Echidna.Shrink (removeReverts, replaceByNoCall, shrinkTestWith, tidy)
import Echidna.Test (checkETest, compactVMForReport, getResultFromVM)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (startsLater)
import Echidna.Types.HevmQueue
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestValue(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Unconfirmed (Dispute(..), askHevm, keepFirst)
import Echidna.Worker (pushCampaignEvent)

-- | The environment for a campaign with these threads, and what ends them. It is
-- the same as before without such workers or evm2. Two threads: a failure
-- that hevm looks at for a minute does not hold up the others. More would take
-- more memory. Only one of them shortens.
withThreads :: Env -> VM Concrete -> IO (Env, IO ())
withThreads env0 vm
  | isNothing env0.evm2 || not (any startsLater env0.cfg.campaignConf.cores) = pure (env0, pure ())
  | otherwise = do
      queue <- newHevmQueue
      let env = env0 { hevmQueue = Just queue }
      threads <- forM [False, True] $ forkIO . work env queue
      pure (env, mapM_ killThread threads)
  where
  work env queue shortens = forever $ do
    ran <- runWaiting env queue
    unless ran $ do
      tried <- if shortens then underWayIn queue $ shortenOne env vm queue else pure False
      unless tried $ threadDelay 100_000

underWayIn :: HevmQueue -> IO a -> IO a
underWayIn queue act = (atomically (modifyTVar' queue.underWay (+ 1)) >> act)
  `finally` atomically (modifyTVar' queue.underWay (subtract 1))

-- | 'False' when nothing waits.
runWaiting :: Env -> HevmQueue -> IO Bool
runWaiting env queue = do
  next <- atomically $ readTVar queue.waiting >>= \case
    Empty -> pure Nothing
    job :<| rest -> do
      writeTVar queue.waiting rest
      -- in the same step, so that nobody thinks that all is done
      modifyTVar' queue.underWay (+ 1)
      pure (Just job)
  case next of
    Nothing -> pure False
    Just job -> True <$ (tryAny job >>= either complain pure) `finally` atomically (modifyTVar' queue.underWay (subtract 1))
  where complain e = pushCampaignEvent env $ Failure $ "hevm could not check a sequence: " <> showError env e

-- | For a worker that ends: the campaign ends when the last one does, and until
-- then hevm has to see every failure and the sequences have to be short.
waitUntilDone :: Env -> IO ()
waitUntilDone env = do
  waits <- hasWaiting env
  left <- toShorten env
  unless (not waits && null left) $ threadDelay 100_000 >> waitUntilDone env

-- | The failed tests whose sequences can still get shorter, with their places.
toShorten :: Env -> IO [(Int, IORef EchidnaTest, EchidnaTest, Int)]
toShorten env = fmap catMaybes $ forM (zip [0 ..] env.testRefs) $ \(place, ref) -> do
  test <- readIORef ref
  pure $ case test.state of
    Large tries | tries < env.cfg.campaignConf.shrinkLimit, isShortenedLater env test -> Just (place, ref, test, tries)
    _ -> Nothing

-- | One attempt for the test that had the fewest. 'False' when there is none.
shortenOne :: Env -> VM Concrete -> HevmQueue -> IO Bool
shortenOne env vm queue = toShorten env >>= \case
  [] -> pure False
  tests -> do
    let (place, ref, test, tries) = minimumBy (comparing (\(_, _, _, tries') -> tries')) tests
        begin = Shortening { txs = test.reproducer, stage = Reverts, random = mkStdGen $ hash (env.cfg.campaignConf.seed, show test.testType) }
    now <- Map.findWithDefault begin place <$> readIORef queue.shortening
    tryAny (attempt env vm test now) >>= \case
      Left e -> do
        pushCampaignEvent env $ Failure $ "a failing sequence stays as long as it is: " <> showError env e
        finish ref test
      Right (next, simplest) -> do
        let ends = simplest || tries + 1 >= env.cfg.campaignConf.shrinkLimit
        modifyIORef' queue.shortening $ Map.insert place next
        -- hevm looks at it when the big steps are done, and at the end
        if ends || next.stage == AtRandom && now.stage /= AtRandom
          then settle ref test next (if ends then Solved else Large (tries + 1))
          else void $ replaceTest ref test (test { state = Large (tries + 1) } :: EchidnaTest)
        when ends $ modifyIORef' queue.shortening $ Map.delete place
    pure True
  where
  finish ref test = void $ replaceTest ref test (test { state = Solved } :: EchidnaTest)
  settle ref test next state
    | next.txs == test.reproducer = void $ replaceTest ref test (test { state } :: EchidnaTest)
    | otherwise = do
        (hevm, answer) <- askHevm env vm next.txs $ \end -> (end,) <$> checkETest test end
        case answer of
          Right (end, (value@(BoolValue False), vm')) -> void $ replaceTest ref test (test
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
