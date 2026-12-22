-- | The one background thread of a shard that prepares sequences for the hub:
-- it attributes new points to calls, and minimizes what the hub asked for.
-- Both replay calls and may take long (many seconds for one minimization of a
-- large suite), so the fuzz workers never wait for it. Together its calls stay
-- within @minimizerShare@ of all calls.
module Echidna.Cluster.Background
  ( backgroundLoop
  , backgroundStep
  ) where

import Control.Concurrent.STM
import Control.Monad (forM_, forever, unless, when)
import Control.Monad.Reader (runReaderT)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq(..))
import Data.Set qualified as Set
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import UnliftIO.Exception (tryAny)

import Echidna.Cluster.Breaks (minimizeBreak)
import Echidna.Cluster.Hooks (mkCandidate, queueCandidate)
import Echidna.Cluster.Minimizer
import Echidna.Cluster.Points (markKnown, missingPoints)
import Echidna.Cluster.Queue (popBest)
import Echidna.Cluster.Worker (expectedCost, withinShare)
import Echidna.Types.Cluster
import Echidna.Types.Config (Env(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Worker (pushCampaignEvent)

data Job
  = MinimizeBreak !Int !BreakReport
  | Minimize !Int !OfferId !Candidate
    -- ^ With the calls reserved for it
  | Attribute !Finding

backgroundLoop :: Env -> ClusterEnv -> IO ()
backgroundLoop env cluster = forever $ atomically (nextJob cluster) >>= runJob env cluster

-- | Do one job if there is one that the call budget allows; for tests.
backgroundStep :: Env -> ClusterEnv -> IO Bool
backgroundStep env cluster =
  atomically ((Just <$> nextJob cluster) `orElse` pure Nothing) >>= \case
    Nothing -> pure False
    Just job -> True <$ runJob env cluster job

-- | A find that still has its states goes first: it takes a call or two, and the
-- states need much memory while it waits. Otherwise minimizing and attributing
-- take turns, and each waits for its calls when it is its turn: the
-- attributions that replay a whole sequence would use up every call the
-- minimizer waits for, or a queue of minimizations would keep every find
-- waiting. Breaks are few and go first among the minimizations. The newest find
-- goes first among the finds, as the others are the easy ones of the start.
nextJob :: ClusterEnv -> STM Job
nextJob cluster = do
  readTVar cluster.stopping >>= check . not
  c <- readTVar cluster.counters
  reserved <- readTVar cluster.minimizerReserved
  costs <- readTVar cluster.minimizerCosts
  attributeFirst <- readTVar cluster.attributeNext
  let afford = check . withinShare cluster.conf.minimizerShare (c.minimizerCalls + reserved) (totalCalls c)
      reserve txs = do
        let cost = expectedCost cluster.conf.minimizerBudget costs (length txs)
        afford cost
        writeTVar cluster.minimizerReserved (reserved + cost)
        writeTVar cluster.attributeNext True
        pure cost
      minimizeOr other = readTVar cluster.collector.toMinimize >>= \case
        b :<| rest -> do
          cost <- reserve b.txs
          writeTVar cluster.collector.toMinimize rest
          pure (MinimizeBreak cost b)
        Empty -> popBest <$> readTVar cluster.wanted >>= \case
          Just ((ident, candidate), rest) -> do
            cost <- reserve candidate.txs
            writeTVar cluster.wanted rest
            modifyTVar' cluster.minimizing (Set.insert ident)
            pure (Minimize cost ident candidate)
          Nothing -> other
      attributeOr other = readTVar cluster.findings >>= \case
        Empty -> other
        rest :|> finding -> do
          let cheap = not (null finding.before)
              cost = if cheap then length finding.before else length finding.txs
          afford cost
          writeTVar cluster.findings rest
          writeTVar cluster.counters c { minimizerCalls = c.minimizerCalls + cost }
          unless cheap $ writeTVar cluster.attributeNext False
          pure (Attribute finding)
  hasStates <- readTVar cluster.findings >>= \case
    _ :|> finding -> pure (not (null finding.before))
    Empty -> pure False
  if attributeFirst || hasStates then attributeOr (minimizeOr retry) else minimizeOr (attributeOr retry)

runJob :: Env -> ClusterEnv -> Job -> IO ()
runJob env cluster = \case
  MinimizeBreak reserved b -> do
    started <- getMonotonicTime
    used <- minimizeBreak env cluster.conf cluster.collector b
    logJob env started used $ "the break of " <> T.unpack b.handler
    atomically $ do
      settle cluster reserved used
      modifyTVar' cluster.counters $ \c -> c { minimizerCalls = c.minimizerCalls + used }
  Minimize reserved ident candidate -> minimizeWanted env cluster reserved ident candidate
  Attribute finding -> tryAny (attribute env cluster finding) >>= \case
    Left e -> pushCampaignEvent env $ Failure $ "cluster: cannot attribute new coverage: " <> show e
    Right () -> pure ()

-- | One line per minimization: they are the long jobs of this thread.
logJob :: Env -> Double -> Int -> String -> IO ()
logJob env started used what = do
  ended <- getMonotonicTime
  pushCampaignEvent env $ ServerLog $ "cluster: minimized " <> what <> ", " <> show used <> " calls in "
    <> show (round (ended - started) :: Int) <> " s"

-- | Give a reservation back, and remember what the minimization really took.
settle :: ClusterEnv -> Int -> Int -> STM ()
settle cluster reserved used = do
  modifyTVar' cluster.minimizerReserved (subtract reserved)
  modifyTVar' cluster.minimizerCosts $ \(runs, calls) ->
    let !runs' = runs + 1; !calls' = calls + used in (runs', calls')

-- | Queue one candidate per call of the sequence that is the first to reach a
-- point nobody dealt with yet. The wanted points may include some of another
-- sequence; those this one reaches as well are attributed here, the others
-- stay for that one. Only calls that found something when the sequence ran
-- count: the newest find goes first, and must not get the points of an older
-- one that still waits.
attribute :: Env -> ClusterEnv -> Finding -> IO ()
attribute env cluster finding = do
  missing <- Set.fromList <$> missingPoints env cluster.knownPoints
  let calls = [ (index, vm, tx) | (index, vm) <- zip finding.gained finding.before, tx <- take 1 (drop index finding.txs) ]
      replay | null calls = findingCalls cluster.initialVm finding.txs missing
             | otherwise = findingStates calls missing
  reached <- runReaderT replay env
  let found = [ f | f@(index, _) <- reached, null finding.gained || index `elem` finding.gained ]
  markKnown env cluster.knownPoints (Set.fromList (concatMap snd found))
  when (finding.rechecks && null found) $ atomically $
    modifyTVar' cluster.counters $ \c -> c { recheckedEmpty = c.recheckedEmpty + 1 }
  forM_ found $ \(index, points) -> atomically $ do
    let !attributed = AttributedPoints
          { at = finding.foundAt, imported = fst <$> finding.foreignPrefix
          , prefix = maybe 0 snd finding.foreignPrefix, index, points = Set.fromList points }
    modifyTVar' cluster.attributed (attributed :)
    queueCandidate cluster $! mkCandidate (finding.foundAt - cluster.startedOn) finding.txs index points

-- | Minimize a candidate and hand the result to the network thread, or give
-- the reservation back.
minimizeWanted :: Env -> ClusterEnv -> Int -> OfferId -> Candidate -> IO ()
minimizeWanted env cluster reserved ident candidate = do
  let budget = cluster.conf.minimizerBudget
  started <- getMonotonicTime
  -- a failure of the minimizer must not end the thread
  outcome <- tryAny $ runReaderT (runMinimizer budget cluster.initialVm candidate.txs candidate.target) env
  let (result, used) = case outcome of
        Right r -> r
        Left e -> (NotMinimized ("minimizer crashed: " <> T.pack (show e)), budget)
  logJob env started used $ "a sequence of " <> T.unpack candidate.handler <> case result of
    Shortened { txs } -> " from " <> show (length candidate.txs) <> " to " <> show (length txs) <> " calls"
    NotMinimized why -> ", without success: " <> T.unpack why
  atomically $ do
    settle cluster reserved used
    modifyTVar' cluster.minimizing (Set.delete ident)
    let account f = modifyTVar' cluster.counters $ \c -> f c { minimizerCalls = c.minimizerCalls + used }
        abandon why = do
          account $ \c -> c { minimizeFailed = c.minimizeFailed + 1 }
          modifyTVar' cluster.pendingAbandons (Map.insert ident why)
    case result of
      Shortened { txs, certificate } | minimizerProven || cluster.conf.allowUnproven -> do
        account $ \c -> c { minimized = c.minimized + 1 }
        stopping <- readTVar cluster.stopping
        unless stopping $ modifyTVar' cluster.pendingSequences $ Map.insert ident ProvenSequence
          { handler = candidate.handler, points = candidate.points, txs, certificate }
      Shortened {} -> abandon "no proof"
      NotMinimized why -> abandon why
  when (used > budget) $ pushCampaignEvent env $
    Failure $ "cluster: the minimizer used " <> show used <> " calls of a budget of " <> show budget
