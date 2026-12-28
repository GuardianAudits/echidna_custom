{-# LANGUAGE GADTs #-}

-- | What the normal execution path reports to the cluster. Everything here
-- runs on the worker, in short STM transactions.
module Echidna.Cluster.Hooks
  ( finishSequence
  , countRuns
  , mkCandidate
  , queueCandidate
  , queueFinding
  , isOwnCall
  , countShrink
  ) where

import Control.Concurrent.STM
import Control.Monad (unless, when)
import Control.Monad.Reader (MonadIO, liftIO)
import Data.ByteString qualified as BS
import Data.List (foldl', sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Sequence ((|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Vector qualified as V

import EVM.Types (Addr, VM, VMType(Concrete))

import Echidna.ABI (encodeSig, hashSig, signatureCall)
import Echidna.Cluster.Breaks (handlerOf, selectorBytes)
import Echidna.Cluster.Pool (recordSuccess)
import Echidna.Cluster.Queue (insertBounded)
import Echidna.Types.Cluster
import Echidna.Types.Coverage.PointId (CoveragePointId)
import Echidna.Types.Test (EchidnaTest(..), TestState(..))
import Echidna.Types.Signature (SolSignature)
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

-- | Account for an executed sequence, keep it for the hub if it found something,
-- and decide whether it may enter the corpus.
finishSequence
  :: ClusterEnv
  -> SequenceOrigin
  -> [(Int, VM Concrete)] -- ^ The calls that found something, and the state before each
  -> [Tx] -- ^ The calls that led to the saved state where it began, usually none
  -> [Tx] -- ^ The calls that it made
  -> IO Bool
finishSequence cluster origin foundStates earlier made = getPOSIXTime >>= \now -> atomically $ do
  let
    calls = V.fromList txs
    (found, before) = unzip (sortOn fst foundStates)
    foundOwn = filter (isOwnCall cluster . (calls V.!)) found
    intoCorpus = case origin of
      StartupCorpus -> not (null found)
      FromHub _ -> False
      _ -> not (null foundOwn)
    fromHub = case origin of FromHub _ -> True; _ -> False
  unless (fromHub || null found) $
    queueFinding cluster Finding
      { txs = take (maximum found + 1) txs
      , gained = found
      , before
      , foundAt = realToFrac now
      , foreignPrefix = case origin of FromPool ident len -> Just (ident, len); _ -> Nothing
      , rechecks = False
      }
  case origin of
    FromPool _ len -> when (any (>= len) foundOwn) $ modifyTVar' cluster.pool recordSuccess
    _ -> pure ()
  modifyTVar' cluster.counters $ \c -> c
    { sequenceCalls = c.sequenceCalls + length made
    , waits = c.waits + length (filter isWait made)
    , foreignCalls = c.foreignCalls + length (filter (not . isOwnCall cluster) made)
    , foreignOnlySequences = c.foreignOnlySequences +
        (if fromHub || null found || intoCorpus then 0 else 1)
    }
  pure intoCorpus
  where
    txs = earlier <> made
    isWait tx = case tx.call of NoCall -> True; _ -> False

-- | Count sequences that found nothing: how many calls of which function, and
-- those that may be calls of none.
countRuns :: ClusterEnv -> [(Addr, SolSignature, Int)] -> [Tx] -> STM ()
countRuns cluster calls others = modifyTVar' cluster.counters $ \c -> c
  { sequenceCalls = c.sequenceCalls + sum [ n | (_, _, n) <- calls ] + length others
  , foreignCalls = c.foreignCalls + sum [ n | (addr, signature, n) <- calls, signature `Set.notMember` own addr ]
      + length (filter (not . isOwnCall cluster) others)
  }
  where own addr = Map.findWithDefault mempty addr cluster.ownHandlers

-- | The background thread attributes one at a time; when it does not keep up,
-- the oldest one goes. Only the newest keep their states, which need much
-- memory; the others are replayed from the start.
queueFinding :: ClusterEnv -> Finding -> STM ()
queueFinding cluster finding = do
  waiting <- readTVar cluster.findings
  let queue = waiting |> finding
      excess = max 0 (Seq.length queue - cluster.conf.candidateQueueSize)
      kept = Seq.drop excess queue
      withoutStates = Seq.length kept - statesKept - 1
  -- the ones before it have lost theirs already
  writeTVar cluster.findings $! Seq.adjust' (\f -> f { before = [] } :: Finding) withoutStates kept
  countDrops cluster excess

-- | How many of the waiting finds keep the states of their calls.
statesKept :: Int
statesKept = 32

countDrops :: ClusterEnv -> Int -> STM ()
countDrops cluster dropped = unless (dropped == 0) $
  modifyTVar' cluster.counters $ \n -> n { candidatesDropped = n.candidatesDropped + dropped }

mkCandidate :: Double -> [Tx] -> Int -> [CoveragePointId] -> Candidate
mkCandidate foundAfter txs ix points = Candidate
  { txs = foldl' (flip seq) () upToTarget `seq` upToTarget
  , target = ix
  , points = Set.fromList points
  , handler = maybe "" handlerOf (listToMaybe (drop ix txs))
  , foundAfter
  }
  where upToTarget = take (ix + 1) txs

-- | Finds from after the warmup come first, the newest at the front. The ones
-- from before it have by far the most points, but every shard makes them within
-- a minute; among those, many points early in a sequence come first.
queueCandidate :: ClusterEnv -> Candidate -> STM ()
queueCandidate cluster c = do
  queue <- readTVar cluster.candidates
  let priority
        | c.foundAfter > fromIntegral cluster.conf.warmup = 1e9 + c.foundAfter
        | otherwise = fromIntegral (Set.size c.points) / fromIntegral (c.target + 1)
      (queue', dropped) = insertBounded cluster.conf.candidateQueueSize priority c queue
  writeTVar cluster.candidates queue'
  countDrops cluster dropped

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
