-- | Medusa's pruning of the corpus, for workers with the rule 'pruneEvery'
-- (fuzzing/corpus/corpus_pruner.go, fuzzing/corpus/corpus.go:498-588).
--
-- Every sequence was new when it was kept, but one that came later can reach
-- all that an earlier one does. So now and then all of them run again, in random
-- order, and one that adds nothing to those before it is not used any more. Its
-- file in the corpus folder stays.
module Echidna.Prune (startPruning, pruneCorpus) where

import Control.Concurrent (ThreadId, forkIO, newMVar, threadDelay)
import Control.Monad (filterM, foldM)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import System.Random (mkStdGen, randoms)
import UnliftIO.Exception (tryAny)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Evm2 (Judging, isNewTo, judgeAfresh, newJudging)
import Echidna.Exec (resetTxTransientState)
import Echidna.Minimize.Replay (execFast, newQueries, privateEnv)
import Echidna.Onchain (showError)
import Echidna.Types.Campaign (CampaignConf(..), rulesFor)
import Echidna.Types.Config (EConfig(..), Env(..), corpusFor)
import Echidna.Types.Core (CoreKind, Rules(..), kindsIn, nameOf)
import Echidna.Types.Corpus (corpusEntries, deleteCorpus)
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Worker (CampaignEvent(ServerLog))
import Echidna.Worker (pushCampaignEvent)

-- | A thread for each kind of worker with such a corpus, as long as the campaign
-- runs. Without coverage there is no corpus to prune (fuzzing/fuzzer.go:210). A 'deterministic'
-- campaign does without: it would depend on the clock what the worker finds in the corpus.
startPruning :: Env -> VM Concrete -> Int -> IO [ThreadId]
startPruning env vm seed = sequence
  [ forkIO $ do
      judging <- newJudging
      -- a machine of its own: the thread that shortens would send it another state for every call
      replayer <- newMVar =<< newIORef Nothing
      pruneAgain (evm2 { replayer } :: Evm2) kind minutes seed judging
  | not conf.deterministic
  , conf.coverageEnabled
  , Just evm2 <- [env.evm2]
  , kind <- kindsIn conf.cores
  , Just minutes <- [(rulesFor conf kind).pruneEvery] ]
  where
  conf = env.cfg.campaignConf
  pruneAgain evm2 kind minutes roundSeed judging = do
    threadDelay (minutes * 60_000_000)
    -- after an error Medusa's pruner stops too, and the campaign goes on
    tryAny (pruneCorpus env evm2 judging kind vm roundSeed) >>= \case
      Left e -> say $ "pruning the corpus stopped: " <> take 1000 (showError env e)
      Right (removed, before) -> do
        say $ "pruned " <> show removed <> " of " <> show before <> " sequences of the " <> nameOf kind <> " corpus"
        pruneAgain evm2 kind minutes (roundSeed + 1) judging
  say = pushCampaignEvent env . ServerLog

-- | Prune once. The answer is how many sequences left the corpus, and how many
-- there were. Workers can add to it meanwhile, and what they add stays.
pruneCorpus :: Env -> Evm2 -> Judging -> CoreKind -> VM Concrete -> Int -> IO (Int, Int)
pruneCorpus env evm2 judging kind vm seed = do
  entries <- corpusEntries <$> readIORef (corpusFor env kind)
  judgeAfresh env evm2 start judging
  private <- privateEnv env
  needless <- filterM (fmap not . addsSomething private . snd) (shuffled entries)
  atomicModifyIORef' (corpusFor env kind) $ \now -> (deleteCorpus needless now, ())
  pure (length needless, length entries)
  where
  start = resetTxTransientState vm
  shuffled = map snd . sortOn fst . zip (randoms (mkStdGen seed) :: [Int])

  -- Only the last call is compared (corpus.go:372-393): a sequence was kept for
  -- it, and for each call before that found something there is a shorter one.
  addsSomething private txs = do
    queries <- newQueries
    answer <- tryAny $ do
      beforeLast <- foldM (\state tx -> snd <$> execFast (Just evm2) private queries state tx) start (init txs)
      isNewTo env evm2 judging (resetTxTransientState beforeLast) (last txs)
    -- what cannot run here stays
    pure $ case answer of { Right (Just new) -> new; _ -> True }
