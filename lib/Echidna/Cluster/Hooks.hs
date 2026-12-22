{-# LANGUAGE GADTs #-}

-- | What the normal execution path reports to the cluster. Everything here
-- runs on the worker, in short STM transactions.
module Echidna.Cluster.Hooks
  ( finishSequence
  , mkCandidate
  , queueCandidate
  , isOwnCall
  , handlerOf
  , reportBreak
  , countShrink
  ) where

import Control.Concurrent.STM
import Control.Monad (unless)
import Control.Monad.Reader (MonadIO, MonadReader, ask, liftIO, runReaderT)
import Data.ByteString qualified as BS
import Data.List (foldl')
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Sequence ((|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Vector qualified as V
import UnliftIO.Exception (tryAny)

import EVM.Types hiding (Env)

import Echidna.ABI (encodeSig, hashSig, signatureCall)
import Echidna.Cluster.Minimizer (breakReason)
import Echidna.Cluster.Pool (recordOutcome)
import Echidna.Cluster.Queue (insertBounded)
import Echidna.Events (decodeRevertMsg)
import Echidna.Types.Cluster
import Echidna.Types.Config (Env(..))
import Echidna.Types.Coverage.PointId (CoveragePointId)
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), isOptimizationTest)
import Echidna.Types.Tx (Tx(..), TxCall(..))

-- | Whether this shard generates calls like this one.
isOwnCall :: ClusterEnv -> Tx -> Bool
isOwnCall cluster tx = case tx.call of
  SolCall call -> signatureCall call `Set.member` own
  SolCalldata bytes -> any ((== BS.take 4 bytes) . selectorBytes . hashSig . encodeSig) own
  SolCreate _ -> True
  -- waiting belongs to nobody
  NoCall -> True
  where
    own = Map.findWithDefault mempty tx.dst cluster.ownHandlers
    selectorBytes = selector' . (.unFunctionSelector)
    selector' w = BS.pack [ fromIntegral (w `div` (256 ^ i)) | i <- [3, 2, 1, 0 :: Int] ]

handlerOf :: Tx -> Text
handlerOf tx = case tx.call of
  SolCall call -> encodeSig (signatureCall call)
  SolCalldata bytes -> "calldata " <> T.pack (show (BS.take 4 bytes))
  SolCreate _ -> "constructor"
  NoCall -> "wait"

-- | Account for an executed sequence, keep it for the hub if it found something,
-- and decide whether it may enter the corpus.
finishSequence
  :: ClusterEnv
  -> SequenceOrigin
  -> [Int] -- ^ Indices of the calls that found something
  -> [Tx]
  -> IO Bool
finishSequence cluster origin found txs = atomically $ do
  let
    calls = V.fromList txs
    foundOwn = filter (isOwnCall cluster . (calls V.!)) found
    intoCorpus = case origin of
      StartupCorpus -> not (null found)
      FromHub _ -> False
      _ -> not (null foundOwn)
    fromHub = case origin of FromHub _ -> True; _ -> False
  unless (fromHub || null found) $
    queueFinding cluster Finding { txs = take (maximum found + 1) txs }
  case origin of
    FromPool ident len ->
      modifyTVar' cluster.pool $
        recordOutcome cluster.conf.trialUses ident (any (>= len) foundOwn)
    _ -> pure ()
  modifyTVar' cluster.counters $ \c -> c
    { sequenceCalls = c.sequenceCalls + length txs
    , waits = c.waits + length (filter isWait txs)
    , foreignCalls = c.foreignCalls + length (filter (not . isOwnCall cluster) txs)
    , foreignOnlySequences = c.foreignOnlySequences +
        (if fromHub || null found || intoCorpus then 0 else 1)
    }
  pure intoCorpus
  where
    isWait tx = case tx.call of NoCall -> True; _ -> False

-- | The background thread attributes one at a time; when it does not keep up,
-- the oldest one goes.
queueFinding :: ClusterEnv -> Finding -> STM ()
queueFinding cluster finding = do
  waiting <- readTVar cluster.findings
  let queue = waiting |> finding
      excess = max 0 (Seq.length queue - cluster.conf.candidateQueueSize)
  writeTVar cluster.findings (Seq.drop excess queue)
  countDrops cluster excess

countDrops :: ClusterEnv -> Int -> STM ()
countDrops cluster dropped = unless (dropped == 0) $
  modifyTVar' cluster.counters $ \n -> n { candidatesDropped = n.candidatesDropped + dropped }

mkCandidate :: [Tx] -> Int -> [CoveragePointId] -> Candidate
mkCandidate txs ix points = Candidate
  { txs = foldl' (flip seq) () upToTarget `seq` upToTarget
  , target = ix
  , points = Set.fromList points
  , handler = maybe "" handlerOf (listToMaybe (drop ix txs))
  }
  where upToTarget = take (ix + 1) txs

-- | Many points early in a sequence come first: cheap to minimize, and useful.
queueCandidate :: ClusterEnv -> Candidate -> STM ()
queueCandidate cluster c = do
  queue <- readTVar cluster.candidates
  let priority = fromIntegral (Set.size c.points) / fromIntegral (c.target + 1)
      (queue', dropped) = insertBounded cluster.conf.candidateQueueSize priority c queue
  writeTVar cluster.candidates queue'
  countDrops cluster dropped

-- | Queue a falsified test for the hub. The reason takes one replay of the
-- sequence; this happens at most once per test.
reportBreak
  :: (MonadIO m, MonadReader Env m)
  => ClusterEnv
  -> VM Concrete -- ^ After the last call
  -> EchidnaTest
  -> m ()
reportBreak cluster vm test = unless (isOptimizationTest test) $ do
  env <- ask
  reason <- liftIO $ either (const Nothing) id <$>
    tryAny (runReaderT (breakReason cluster.initialVm test.reproducer) env)
  let
    txs = test.reproducer
    handler = case test.testType of
      AssertionTest _ sig _ -> encodeSig sig
      PropertyTest name _ -> name
      CallTest name _ -> name <> maybe "" ((" in " <>) . handlerOf) (listToMaybe (reverse txs))
      OptimizationTest name _ -> name
      Exploration -> "exploration"
    breakId = T.drop 2 . T.pack . show . keccak' . encodeUtf8 . T.pack $
      show (cluster.conf.shard, handler, txs)
    report = BreakReport { breakId, handler, reason, outcome = lastOutcome vm, txs }
  liftIO $ atomically $ do
    modifyTVar' cluster.pendingBreaks $ Map.insert breakId report
    modifyTVar' cluster.counters $ \c -> c { breaksFound = c.breaksFound + 1 }

lastOutcome :: VM Concrete -> Text
lastOutcome vm = case vm.result of
  Just (VMFailure (Revert (ConcreteBuf bs))) ->
    fromMaybe ("revert with " <> T.pack (show (BS.length bs)) <> " bytes") (decodeRevertMsg True bs)
  Just (VMFailure err) -> T.pack (show err)
  _ -> "no revert"

-- | Shrinking runs outside the call counters. Estimate it, so that the cost of
-- breaks in foreign handlers stays visible.
countShrink :: MonadIO m => ClusterEnv -> EchidnaTest -> m ()
countShrink cluster test = case test.state of
  Large _ | n > 0 -> liftIO $ atomically $ modifyTVar' cluster.counters $ \c -> c
    { shrinkCalls = c.shrinkCalls + cost
    , foreignShrinkCalls = c.foreignShrinkCalls + (if ownBreak then 0 else cost)
    }
  _ -> pure ()
  where
    n = length test.reproducer
    -- one pass that removes reverts, one that tries the smaller sequence
    cost = 2 * n - 1
    ownBreak = maybe True (isOwnCall cluster) (listToMaybe (reverse test.reproducer))
