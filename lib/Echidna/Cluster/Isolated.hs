-- | A shard without a cluster. It keeps its breaks with the same code and in
-- the same files as a hub, so that isolated runs can be compared with a
-- cluster and merged into one list. Nothing else about the campaign changes.
module Echidna.Cluster.Isolated
  ( withLocalBreaks
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_, forever, void, when)
import Data.IORef
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq(..))
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import UnliftIO.Async (withAsync)
import UnliftIO.Exception (finally, throwIO, tryAny)

import Echidna.Cluster.Breaks
import Echidna.Cluster.Hub.Files
import Echidna.Cluster.Hub.Log (closeLog)
import Echidna.Cluster.Hub.State
import Echidna.Cluster.Minimizer (minimizerProven)
import Echidna.Cluster.Protocol
import Echidna.Cluster.Setup (buildReference, clusterStateDir)
import Echidna.Cluster.Worker (expectedCost, withinShare)
import Echidna.Types.Cluster
import Echidna.Types.Config (Env(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Worker (pushCampaignEvent)

-- | Run a campaign and store its breaks in the state directory.
withLocalBreaks :: Env -> ClusterConf -> BreakCollector -> IO a -> IO a
withLocalBreaks env conf collector campaign = do
  let dir = clusterStateDir env.cfg conf
  build <- buildReference env collector.initialVm
  now <- getPOSIXTime
  createHubDirectory dir
  (hubLog, st0) <- openRecords dir ("isolated " <> conf.shard) >>= either (throwIO . userError) pure
  state <- newIORef st0
  let
    hubConf = HubConf { reservationTimeout = 0, allowUnproven = True }
    -- only one thread at a time gets here
    feed input = do
      time <- getMonotonicTime
      (st', effects) <- step hubConf time input <$> readIORef state
      storeRecords dir hubLog (const (pure ())) [ r | Persist r <- effects ]
      writeIORef state st'
      pure [ m | Send _ m <- effects ]
    deliver = do
      waiting <- readTVarIO collector.pending
      forM_ waiting $ \b -> feed (Received 0 (breakMessage b)) >>= mapM_ (\case
        BreakAck { breakId, minimize } -> atomically $ acknowledgeBreak collector breakId (minimize && mayMinimize)
        _ -> pure ())
      shorter <- atomically $ swapTVar collector.pendingMinimized mempty
      forM_ (Map.toList shorter) $ \(breakId, (txs, certificate)) ->
        feed (Received 0 MinimizedBreak { breakId, txs, certificate })
    report = do
      totals <- atomically $ hitTotals collector
      void $ feed (Received 0 Hits { totals })
      time <- getMonotonicTime
      readIORef state >>= writeStatus dir time
    store n = do
      tryAny (deliver >> when (n `mod` conf.statsInterval == 0) report) >>= complain
      threadDelay 1000000
      store (n + 1)
    complain = \case
      Left e -> pushCampaignEvent env $ Failure $ "cannot store breaks: " <> show e
      Right () -> pure ()
  answer <- feed $ Joined 0 Hello
    { protocol = protocolVersion, token = "", shard = conf.shard, runId = T.pack (show now), build, proven = minimizerProven }
  forM_ [ why | Rejected why <- answer ] $ \why -> throwIO $ userError $
    "the breaks in " <> dir <> " are not from this build: " <> T.unpack why
  costs <- newTVarIO (0, 0)
  flip finally (closeLog hubLog) $ do
    result <- withAsync (store (0 :: Int)) $ \_ -> withAsync (forever (minimizeNext costs)) $ \_ -> campaign
    tryAny (deliver >> report) >>= complain
    pure result
  where
  mayMinimize = minimizerProven || conf.allowUnproven

  -- within the same share of the calls as in a cluster
  minimizeNext costs = do
    next <- atomically $ readTVar collector.toMinimize >>= \case
      Empty -> retry
      b :<| rest -> do
        total <- readTVar collector.executed
        used <- readTVar collector.replayed
        cost <- (\c -> expectedCost conf.minimizerBudget c (length b.txs)) <$> readTVar costs
        check $ withinShare conf.minimizerShare used (total + used) cost
        b <$ writeTVar collector.toMinimize rest
    used <- minimizeBreak env conf collector next
    atomically $ do
      modifyTVar' collector.replayed (+ used)
      modifyTVar' costs $ \(runs, calls) -> let !r = runs + 1; !c = calls + used in (r, c)
