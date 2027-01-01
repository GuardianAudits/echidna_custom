{-# LANGUAGE GADTs #-}

-- | What a fuzz worker of a shard does between two looks at its messages:
-- replay an import, or fuzz.
module Echidna.Cluster.Worker
  ( clusterStep
  , withinShare
  , expectedCost
  ) where

import Control.Concurrent.STM
import Control.Monad (replicateM, void, when)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.Random.Strict (MonadRandom, getRandom, getRandomR)
import Control.Monad.Reader (MonadIO, MonadReader, ask, asks, liftIO)
import Control.Monad.State.Strict (MonadState, gets)
import Data.IORef (newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq(..), (|>))
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)

import EVM.Types (Expr(LitAddr), VM(..), VMType(Concrete))
import EVM.Types qualified as EVM (Env(..))

import Echidna.Cluster.Breaks (handlerOf)
import Echidna.Cluster.Hooks (queueFinding)
import Echidna.Cluster.Points (callCoverage, markKnown)
import Echidna.Cluster.Pool (PoolEntry(..), admit, draw, insertInto, mixInto, poolCount)
import Echidna.Execution (callseqFrom, leaveStart)
import Echidna.Mutator.Corpus (selectFromCorpus)
import Echidna.Transaction (genTx)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..))
import Echidna.Types.Cluster
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (isDeep)
import Echidna.Types.Corpus (corpusNull)
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Worker (pushCampaignEvent)

clusterStep
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => ClusterEnv
  -> m ()          -- ^ Publish the current worker state
  -> VM Concrete
  -> m ()          -- ^ Make and run a sequence as without a cluster
  -> m ()
clusterStep cluster publishState vm ownSequence =
  liftIO (atomically $ takeImport cluster) >>= \case
    Just imported -> replayImport cluster publishState vm imported
    Nothing -> fuzz
  where
  fuzz = do
    chosen <- chooseImport
    case chosen of
      Nothing -> ownSequence
      Just (ident, imported) -> do
        env <- ask
        let seqLen = env.cfg.campaignConf.seqLen
        own <- ownPiece (seqLen - length imported)
        (start, afterImport) <- if any isWait imported then insertInto imported own else mixInto imported own
        rest <- replicateM (seqLen - length start) (genTx env.world vm.env.contracts)
        void $ callseqFrom (FromPool ident afterImport) publishState vm (start ++ rest)

  -- What to mix an import into: nothing, so that the sequence starts with the
  -- import, or the first calls of a sequence of the corpus. The import itself is
  -- never cut. The standard mutators would always lose its last call, the one it
  -- was minimized for. This corpus is that of the echidna workers, and workers of
  -- deep kinds take no calls of others.
  ownPiece room = do
    deep <- gets (isDeep . (.core))
    corpus <- asks (.corpusRef) >>= liftIO . readIORef
    mix <- (< cluster.conf.mixProbability) <$> getRandom
    if deep || not mix || corpusNull corpus then pure [] else do
      txs <- selectFromCorpus corpus
      n <- getRandomR (1, max 1 (length txs))
      pure $ take (min room n) txs

  chooseImport = do
    unused <- liftIO $ (== 0) . poolCount <$> readTVarIO cluster.pool
    if unused then pure Nothing else do
      useImport <- (< cluster.conf.poolProbability) <$> getRandom
      if not useImport then pure Nothing else do
        r <- getRandom
        liftIO $ atomically $ do
          pool <- readTVar cluster.pool
          case draw cluster.conf.importUses r pool of
            Nothing -> pure Nothing
            Just ((ident, entry), pool') -> do
              writeTVar cluster.pool $! pool'
              pure (Just (ident, entry.txs))

  isWait tx = case tx.call of NoCall -> True; _ -> False

-- | Whether spending @want@ more calls keeps the @used@ ones within their
-- share of the total.
withinShare :: Double -> Int -> Int -> Int -> Bool
withinShare share used total want =
  fromIntegral (used + want) <= share * fromIntegral total

-- | The calls one more minimization of a sequence of this length will probably
-- take: the average so far. Before the first one, about what the proof alone
-- needs. The budget is only its hard limit, more than ten times the average, so
-- waiting until that fits would keep a slow shard silent for most of an hour.
expectedCost :: Int -> (Int, Int) -> Int -> Int
expectedCost budget (runs, calls) len
  | runs == 0 = min budget (4 * len)
  | otherwise = min budget (max len (calls `div` runs))

-- | Take the next import if the import budget allows its replay. Its calls,
-- and the repeated last one, are charged here, so workers cannot overdraw.
takeImport :: ClusterEnv -> STM (Maybe ImportedSequence)
takeImport cluster = readTVar cluster.imports >>= \case
  Empty -> pure Nothing
  next :<| rest -> do
    c <- readTVar cluster.counters
    let cost = length next.txs + 1
    if withinShare cluster.conf.importShare c.importCalls (totalCalls c) cost
      then do
        writeTVar cluster.imports rest
        writeTVar cluster.counters c { importCalls = c.importCalls + cost }
        pure (Just next)
      else pure Nothing

-- | Run an import through the normal execution path, so that coverage and
-- assertion checks see it, then admit it to the pool if its last call reached
-- what the offer promised.
replayImport
  :: (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)
  => ClusterEnv -> m () -> VM Concrete -> ImportedSequence -> m ()
replayImport cluster publishState vm imported
  | null imported.txs || not (all deployed imported.txs) =
      count $ \c -> c { importsInvalid = c.importsInvalid + 1 }
  -- the hub never sends a shard its own: this one is from before a sync, and
  -- nothing about it counts for the new build until it is proven again
  | imported.origin == cluster.conf.shard = do
      ignored <- liftIO $ newIORef Nothing
      void $ callseqFrom (FromHub ignored) publishState vm imported.txs
      now <- realToFrac <$> liftIO getPOSIXTime
      count $ \c -> c { rechecked = c.rechecked + 1 }
      liftIO $ atomically $ queueFinding cluster Finding { txs = imported.txs, gained = [], before = [], foundAt = now, foreignPrefix = Nothing, rechecks = True }
  | otherwise = do
      seqLen <- asks (.cfg.campaignConf.seqLen)
      beforeLastRef <- liftIO $ newIORef Nothing
      (after, _) <- callseqFrom (FromHub beforeLastRef) publishState vm imported.txs
      reached <- liftIO (readIORef beforeLastRef) >>= \case
        Just beforeLast -> fst <$> callCoverage beforeLast (last imported.txs)
        Nothing -> pure mempty
      -- found elsewhere already, so not to be attributed to a call here
      env <- ask
      liftIO $ markKnown env cluster.knownPoints reached
      let missing = imported.points Set.\\ reached
      count $ \c -> c { importsReplayed = c.importsReplayed + 1, checkCalls = c.checkCalls + 1 }
      -- where it ended the workers of deep kinds of this shard can begin, also after
      -- one that is too long for the pool of imports
      when (Set.null missing) $ do
        (kind, values) <- gets $ \worker -> (worker.core, worker.storedValues)
        liftIO $ leaveStart env kind [] imported.txs values after
      if | not (Set.null missing) -> reportMismatch missing
         -- nothing could be generated after it
         | length imported.txs >= seqLen ->
             count $ \c -> c { importsInvalid = c.importsInvalid + 1 }
         | otherwise -> liftIO $ atomically $ modifyTVar' cluster.pool $
             admit cluster.conf.poolSize imported.number imported.handler imported.txs
  where
  count = liftIO . atomically . modifyTVar' cluster.counters
  deployed tx = case tx.call of
    NoCall -> True
    _ -> LitAddr tx.dst `Map.member` vm.env.contracts
  reportMismatch missing = do
    env <- ask
    let detail = T.pack $ "import " <> show imported.number <> " from " <> T.unpack imported.origin
          <> " (" <> T.unpack (handlerOf (last imported.txs)) <> ") misses " <> show (Set.size missing)
          <> " of " <> show (Set.size imported.points) <> " promised points, first: " <> show (Set.findMin missing)
    liftIO $ do
      atomically $ do
        modifyTVar' cluster.counters $ \c -> c { importMismatches = c.importMismatches + 1 }
        modifyTVar' cluster.pendingMismatches (|> MismatchReport
          { number = imported.number, missing = Set.size missing
          , promised = Set.size imported.points, detail })
      pushCampaignEvent env $ Failure $ "WARNING: cluster import mismatch, " <> T.unpack detail
        <> ". The hosts do not run the same setup, or replays are not deterministic."
