{-# LANGUAGE GADTs #-}

-- | @foundryRuns: both@: every run of a foundry worker is made in Rust and here, and
-- all that Rust would have reported about it is compared. It is to find mistakes in
-- the quick way, and no way to fuzz.
module Echidna.FoundryCompare (comparing) where

import Control.Monad (forM, unless, void, when)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ask)
import Control.Monad.State.Strict (MonadState, evalStateT, get)
import Data.IORef (readIORef)
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Foreign (castPtr, withArray)

import EVM.Types hiding (Env)

import Echidna.Evm2 (applyChange, countNote, noteDifferent, sameOutcome, takeCounts, takeCountsAnd)
import Echidna.Evm2.Words
import Echidna.Foundry (FoundryCore(..), SavedState(..))
import Echidna.FoundryBatch
import Echidna.HevmQueue (unsureTests)
import Echidna.LogicalCoverage (addFunctionSums)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), getNFuzzWorkers)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Evm2 (Evm2, Shared(..))
import Echidna.Types.Test (isOpen)

-- | How often each instruction ran and how often in a frame that reverted, by the
-- machine's number of the code and the place in it.
type Hits = Map (Int, Int) (Int, Int)

-- | Run the action, which plays the run again and says how it ended and whether it
-- found coverage. If Rust gave its own numbers for this run, compare them.
comparing
  :: (MonadIO m, MonadReader Env m, MonadState WorkerState m)
  => Evm2 -> FoundryCore -> VM Concrete -> GivenBack -> m (VM Concrete, Bool) -> m ()
comparing evm2 core vm run again = case run.compared of
  Nothing -> () <$ again
  Just alone -> do
    env <- ask
    liftIO $ takeCounts evm2 core.worker
    failed <- liftIO $ failedTests env
    worker <- get
    (after, new) <- again
    worker' <- get
    hits <- liftIO $ takeCountsAnd evm2 core.worker getHits
    failed' <- liftIO $ failedTests env
    inRust <- liftIO $ withArray alone.hits $ evalStateT getHits . castPtr
    logic <- addFunctionSums env.cfg.campaignConf.logicalCoverageMaxReasons vm alone.sums.functions worker.logicalCoverage
    begin <- liftIO $ maybe (pure vm) (fmap (.state) . core.playAhead) $ if null run.before then Nothing else Just run.before
    learned <- liftIO $ readIORef core.shared.learned
    let kinds = map fst run.why
        contracts = foldl' (applyChange learned) begin.env.contracts alone.changes
        oneWorker = getNFuzzWorkers env.cfg.campaignConf == 1
        differs name a b = [ name <> ": in Rust " <> a <> ", here " <> b | a /= b ]
        differences = concat
          [ [ "state: " <> what | what <- sameOutcome (VMSuccess mempty, after { env = after.env { contracts } }) (VMSuccess mempty, after) ]
          , differs "calls" (show $ alone.sums.calls + alone.sums.runs) (show $ worker'.ncalls - worker.ncalls)
          , differs "gas" (show alone.sums.gas) (show $ worker'.totalGas - worker.totalGas)
          , [ "line hits: " <> show (take 3 $ Map.toList $ apart inRust seen) | Just seen <- [hits], inRust /= seen ]
          , [ "logical coverage" | null alone.sums.others, logic /= worker'.logicalCoverage ]
          , [ "new coverage here, nothing new in Rust" | new, SomethingNew `notElem` kinds, Forgotten `notElem` kinds ]
          , [ "a test failed without a sign" | oneWorker, not (failed' `Set.isSubsetOf` failed), Sign `notElem` kinds, Question `notElem` kinds ]
          ]
    _ <- liftIO $ countNote evm2 "evm2: runs compared, in Rust and here"
    -- no wrong result, but played twice for nothing: for Rust a contract that was
    -- deployed again with other immutables is another code
    when (oneWorker && not new && SomethingNew `elem` kinds) $ liftIO $ void $
      countNote evm2 "evm2: runs with something new for Rust and nothing new here"
    unless (null differences) $ liftIO $ noteDifferent evm2 "a run in Rust" differences
  where
  apart a b = Map.filter (uncurry (/=)) $ Map.unionWith (\(x, _) (_, y) -> (x, y))
    ((, (0, 0)) <$> a) (((0, 0),) <$> b)

-- | The numbers of the tests that failed, also of those that hevm has not confirmed.
failedTests :: Env -> IO (Set.Set Int)
failedTests env = do
  unsure <- unsureTests env
  failed <- forM (zip [0 ..] env.testRefs) $ \(n, ref) -> (\test -> [ n | not (isOpen test) || ref `elem` unsure ]) <$> readIORef ref
  pure $ Set.fromList $ concat failed

-- | What @evm2_machine_counts@ writes.
getHits :: Reader Hits
getHits = do
  _runTwice <- int
  units <- times $ do
    unit <- int
    pieces <- times $ (,,) <$> int <*> int <*> times int
    pure [ ((unit, pc), (entries, reverted)) | (entries, reverted, pcs) <- pieces, pc <- pcs ]
  pure $ Map.fromListWith (\(a, b) (c, d) -> (a + c, b + d)) $ concat units
