{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE RecordWildCards #-}

-- | The shard's network thread. It talks to the hub, reconnects when the hub
-- goes away, and keeps the import cursor on disk. The workers never wait for
-- it, and nothing that happens here can stop them.
module Echidna.Cluster.Client
  ( withClusterAgent
  , withClusterAgentUsing
  , SavedState(..)
  , saveState
  , restoreState
  , recheckFile
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM
import Control.Monad (forM_, forever, unless, void, when)
import Data.Aeson (FromJSON, ToJSON, decodeFileStrict', encodeFile)
import Data.Foldable (toList)
import Data.List (partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Sequence (Seq(..), (|>))
import Data.Sequence qualified as Seq
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)
import Network.WebSockets.Connection.PingPong (defaultPingPongOptions, withPingPong)
import System.Directory (createDirectoryIfMissing, doesFileExist, removeFile, renameFile)
import System.FilePath ((</>), (<.>))
import System.Random (randomIO, randomRIO)
import System.Timeout (timeout)
import UnliftIO.Async (race_, withAsync)
import UnliftIO.Exception (Exception, finally, fromException, throwIO, tryAny)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Cluster.Background (backgroundLoop)
import Echidna.Cluster.Breaks (acknowledgeBreak, hitTotals, localKey, sendAgain)
import Echidna.Cluster.Hooks (queueCandidate)
import Echidna.Cluster.Isolated (withLocalBreaks)
import Echidna.Cluster.Minimizer (minimizerProven)
import Echidna.Cluster.PointsLog (withPointsLog)
import Echidna.Cluster.Pool (ImportId, ImportPool, emptyPool)
import Echidna.Cluster.Protocol
import Echidna.Cluster.Queue (emptyQueue, insertBounded, popBest, queueItems, queueSize)
import Echidna.Cluster.Setup
import Echidna.Cluster.Transport
import Echidna.Types.Cluster hiding (foreignShare, totalCalls)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Worker (pushCampaignEvent)

-- | Run a campaign with the network thread next to it, if there is a cluster.
-- An isolated shard gets its files for the breaks instead.
-- Afterwards the thread gets a few seconds to deliver what is left.
withClusterAgent :: Env -> IO a -> IO a
withClusterAgent env = withClusterAgentUsing (hashInitialState env) env

-- | With another way to hash the initial state; for tests.
withClusterAgentUsing :: (VM Concrete -> IO (Either Text Text)) -> Env -> IO a -> IO a
withClusterAgentUsing hashState env campaign = case env.cluster of
  Nothing | Just conf <- env.cfg.clusterConf, Just collector <- env.breakCollector ->
              withPointsLog env (clusterStateDir env.cfg conf) 60 (pure []) $
                withLocalBreaks env conf collector campaign
          | otherwise -> campaign
  Just cluster -> do
    let stateFile = clusterStateDir env.cfg cluster.conf </> "state.json"
    reference <- newTVarIO =<< buildReferenceWith env =<< hashState cluster.initialVm
    let restore build = forM_ build.stateHash $ \hash -> tryAny (restoreState stateFile hash cluster) >>= \case
          -- nobody listens to campaign events yet
          Right (Just why) -> putStrLn $ "cluster: " <> why
          _ -> pure ()
        -- the hub refuses a shard without a hash, so there is no use in
        -- talking to it before there is one
        currentBuild = readTVarIO reference >>= \build -> if isJust build.stateHash then pure build else
          hashState cluster.initialVm >>= \case
            Left why -> throwIO $ NoStateHash why
            Right hash -> do
              let build' = build { stateHash = Just hash } :: BuildReference
              restore build'
              atomically $ writeTVar reference build'
              pure build'
    restore =<< readTVarIO reference
    queueRechecks (clusterStateDir env.cfg cluster.conf </> recheckFile) cluster
    let save = readTVarIO reference >>= \build -> forM_ build.stateHash $ \hash -> saveState stateFile hash cluster
        finds = atomically $ reverse <$> swapTVar cluster.attributed []
    withPointsLog env (clusterStateDir env.cfg cluster.conf) 60 finds $ withAsync (saverLoop env save) $ \_ ->
      withAsync (networkLoop env cluster currentBuild) $ \_ ->
        withAsync (backgroundLoop env cluster) $ \_ ->
          (campaign <* finish cluster) `finally` tryAny save

-- | Nothing gets minimized any more, so give reservations back, then wait
-- for the last messages, but not for long.
finish :: ClusterEnv -> IO ()
finish cluster = do
  atomically $ do
    left <- map fst . queueItems <$> readTVar cluster.wanted
    writeTVar cluster.wanted emptyQueue
    running <- readTVar cluster.minimizing
    forM_ (left ++ Set.toList running) $ \ident ->
      modifyTVar' cluster.pendingAbandons (Map.insert ident "campaign over")
    writeTVar cluster.stopping True
  void $ timeout 5000000 $ atomically $ do
    connected <- (== Connected) <$> readTVar cluster.hubStatus
    -- without a connection there is no point in waiting; the network thread
    -- clears 'stopping' once the last report is out
    when connected $ readTVar cluster.stopping >>= check . not

-- | A refusal by the hub, as opposed to a network failure.
newtype RefusedByHub = RefusedByHub Text

instance Show RefusedByHub where
  show (RefusedByHub why) = "the hub refused this shard: " <> T.unpack why

instance Exception RefusedByHub

-- | The state could not be hashed yet, mostly because the RPC did not answer.
newtype NoStateHash = NoStateHash Text

instance Show NoStateHash where
  show (NoStateHash why) = "cannot hash the initial state yet, trying again: " <> T.unpack why

instance Exception NoStateHash

networkLoop :: Env -> ClusterEnv -> IO BuildReference -> IO ()
networkLoop env cluster currentBuild = do
  salt <- randomIO :: IO Int
  started <- getPOSIXTime
  go (T.pack (show started <> "/" <> show salt)) 0
  where
  go :: Text -> Int -> IO ()
  go runId failures = do
    result <- tryAny $ connectOnce runId
    wasConnected <- (== Connected) <$> readTVarIO cluster.hubStatus
    atomically requeueUnanswered
    let attempt = if wasConnected then 0 else failures
        backoff = min 60 (2 ^ min 6 attempt) :: Double
        (status, message, pause) = case result of
          Left e | Just (RefusedByHub why) <- fromException e -> (Refused why, show e, 60)
                 | otherwise -> let why = takeWhile (/= '\n') (show e)
                                in (Disconnected (T.pack why), "no connection to the hub: " <> why, backoff)
          Right () -> (Disconnected "closed", "the hub closed the connection", backoff)
    previous <- atomically $ swapTVar cluster.hubStatus status
    -- one line per change, not one per attempt
    unless (sameKind previous status) $ say message
    jitter <- randomRIO (0.75, 1.25)
    threadDelay (round (pause * jitter * 1000000))
    go runId (attempt + 1)

  say = pushCampaignEvent env . ServerLog . ("cluster: " <>)
  sameKind (Disconnected _) (Disconnected _) = True
  sameKind a b = a == b

  -- answers to these offers will never come
  requeueUnanswered = do
    open <- swapTVar cluster.offered mempty
    forM_ open $ queueCandidate cluster

  connectOnce runId = do
    build <- currentBuild
    token <- loadToken cluster.conf.tokenFile >>= either (throwIO . userError) pure
    address <- either (throwIO . userError) pure (parseHubAddress cluster.conf.hub)
    withHubConnection address cluster.conf.caFile $ \conn -> do
      knownHub <- readTVarIO cluster.hubIdent
      sendJSON conn Hello
        { protocol = protocolVersion, token, shard = cluster.conf.shard, runId, build
        , proven = minimizerProven }
      timeout 30000000 (receiveJSON conn) >>= \case
        Nothing -> throwIO $ userError "the hub does not answer"
        Just (Rejected why) -> throwIO $ RefusedByHub why
        Just (Welcome hubId) -> do
          atomically $ do
            -- another hub numbers its sequences differently
            unless (knownHub == Just hubId) $ do
              when (isJust knownHub) $ do
                writeTVar cluster.imports mempty
                writeTVar cluster.pool emptyPool
              writeTVar cluster.cursor 0
              sendAgain cluster.collector
              writeTVar cluster.hubIdent (Just hubId)
            writeTVar cluster.hubStatus Connected
          say $ "connected to hub " <> T.unpack hubId
          talk conn
        Just other -> throwIO $ userError $ "unexpected answer to the hello: " <> take 100 (show other)

  talk conn = do
    credit <- newTVarIO 0
    clock <- newTVarIO =<< getMonotonicTime
    sent <- newTVarIO (mempty, mempty)
    let
      tick = forever $ do
        threadDelay 500000
        getMonotonicTime >>= atomically . writeTVar clock
      receiver = forever $ receiveJSON conn >>= \message -> do
        now <- getMonotonicTime
        atomically $ handleMessage cluster now credit message
      sender statsAt = do
        next <- atomically $
          (Right <$> nextMessage cluster clock credit sent) `orElse` (Left <$> statsDue clock statsAt)
        case next of
          Right message -> sendJSON conn message >> sender statsAt
          Left final -> do
            shardStats env cluster >>= sendJSON conn . Stats
            atomically (hitTotals cluster.collector) >>= sendJSON conn . Hits
            when final $ atomically $ writeTVar cluster.stopping False
            now <- getMonotonicTime
            sender (now + fromIntegral cluster.conf.statsInterval)
    withPingPong defaultPingPongOptions conn $ \_ ->
      race_ tick $ race_ receiver (sender 0)

  -- the last report goes out when everything else is delivered
  statsDue clock statsAt = readTVar cluster.stopping >>= \case
    True -> do
      delivered <- (&&) <$> (null <$> readTVar cluster.pendingSequences)
                        <*> (null <$> readTVar cluster.collector.pending)
      check delivered
      pure True
    False -> do
      now <- readTVar clock
      check (now >= statsAt)
      pure False

-- | The next thing to tell the hub, most important first; retries when there
-- is nothing. The sets hold what was sent on this connection already.
nextMessage
  :: ClusterEnv -> TVar Double -> TVar Int -> TVar (Set Text, Set OfferId) -> STM ShardMessage
nextMessage cluster clock credit sent =
  breakToSend `orElse` minimizedToSend `orElse` sequenceToSend `orElse` abandonToSend `orElse` mismatchToSend
    `orElse` readyToSend `orElse` offerToSend
  where
  breakToSend = do
    (breaks, sequences) <- readTVar sent
    pending <- readTVar cluster.collector.pending
    case Map.lookupMin (Map.withoutKeys pending breaks) of
      Nothing -> retry
      Just (ident, b) -> do
        writeTVar sent (Set.insert ident breaks, sequences)
        pure (breakMessage b)

  -- if this one gets lost, the hub still has the full sequence
  minimizedToSend = readTVar cluster.collector.pendingMinimized >>= \waiting ->
    case Map.minViewWithKey waiting of
      Nothing -> retry
      Just ((breakId, (txs, certificate)), rest) -> do
        writeTVar cluster.collector.pendingMinimized rest
        pure MinimizedBreak { breakId, txs, certificate }

  sequenceToSend = do
    (breaks, sequences) <- readTVar sent
    pending <- readTVar cluster.pendingSequences
    case Map.lookupMin (Map.withoutKeys pending sequences) of
      Nothing -> retry
      Just (ident, s) -> do
        writeTVar sent (breaks, Set.insert ident sequences)
        pure Sequence { offer = ident, handler = s.handler, points = PointSet s.points
                      , txs = s.txs, certificate = s.certificate }

  -- if this one gets lost, the reservation simply expires
  abandonToSend = readTVar cluster.pendingAbandons >>= \pending ->
    case Map.minViewWithKey pending of
      Nothing -> retry
      Just ((ident, reason), rest) -> do
        writeTVar cluster.pendingAbandons rest
        pure Abandon { offer = ident, reason }

  mismatchToSend = readTVar cluster.pendingMismatches >>= \case
    Empty -> retry
    report :<| rest -> writeTVar cluster.pendingMismatches rest >> pure Mismatch { report }

  -- ask for more imports once half of the queue is free
  readyToSend = do
    open <- readTVar credit
    waiting <- Seq.length <$> readTVar cluster.imports
    let free = cluster.conf.importQueueSize - waiting
    check (open == 0 && free > 0 && 2 * free >= cluster.conf.importQueueSize)
    writeTVar credit free
    cursor <- readTVar cluster.cursor
    pure Ready { cursor, credit = free }

  offerToSend = do
    stopping <- readTVar cluster.stopping
    now <- readTVar clock
    check (not stopping && now >= cluster.startedAt + fromIntegral cluster.conf.warmup)
    (due, later) <- partition ((<= now) . fst) <$> readTVar cluster.delayed
    unless (null due) $ do
      writeTVar cluster.delayed later
      forM_ due $ queueCandidate cluster . snd
    offered <- Map.size <$> readTVar cluster.offered
    wanted <- queueSize <$> readTVar cluster.wanted
    minimizing <- Set.size <$> readTVar cluster.minimizing
    unsent <- Map.size <$> readTVar cluster.pendingSequences
    check (offered + wanted + minimizing + unsent < cluster.conf.maxReservations)
    queue <- readTVar cluster.candidates
    case popBest queue of
      Nothing -> retry
      Just (c, rest) -> do
        writeTVar cluster.candidates rest
        ident <- readTVar cluster.nextOfferId
        writeTVar cluster.nextOfferId (ident + 1)
        modifyTVar' cluster.offered (Map.insert ident c)
        pure Offer { offer = ident, handler = c.handler, points = PointSet c.points }

handleMessage :: ClusterEnv -> Double -> TVar Int -> HubMessage -> STM ()
handleMessage cluster now credit = \case
  -- there are never more than 'maxReservations' of them
  Wanted { offer, wanted } -> takeOffer offer >>= mapM_ (\c ->
    modifyTVar' cluster.wanted (fst . insertBounded maxBound (fromIntegral wanted) (offer, c)))
  NotWanted { offer, retryAfter } -> do
    modifyTVar' cluster.pendingSequences (Map.delete offer)
    candidate <- takeOffer offer
    case (candidate, retryAfter) of
      (Just c, Just seconds) -> do
        waiting <- readTVar cluster.delayed
        if length waiting < cluster.conf.candidateQueueSize
          then writeTVar cluster.delayed ((now + fromIntegral seconds, c) : waiting)
          else modifyTVar' cluster.counters $ \n -> n { candidatesDropped = n.candidatesDropped + 1 }
      _ -> pure ()
  Accepted { offer } -> do
    pending <- readTVar cluster.pendingSequences
    when (offer `Map.member` pending) $ do
      writeTVar cluster.pendingSequences (Map.delete offer pending)
      modifyTVar' cluster.counters $ \n -> n { accepted = n.accepted + 1 }
  BreakAck { breakId, minimize } -> acknowledgeBreak cluster.collector breakId $
    minimize && (minimizerProven || cluster.conf.allowUnproven)
  Import { number, origin, handler, points = PointSet points, txs } -> do
    modifyTVar' credit (max 0 . subtract 1)
    cursor <- readTVar cluster.cursor
    when (number > cursor) $ do
      writeTVar cluster.cursor number
      modifyTVar' cluster.imports (|> ImportedSequence { number, origin, handler, points, txs })
  -- only expected in answer to the hello
  Welcome {} -> pure ()
  Rejected {} -> pure ()
  where
    takeOffer offer = do
      open <- readTVar cluster.offered
      writeTVar cluster.offered (Map.delete offer open)
      pure (Map.lookup offer open)

-- * State on disk

-- | What a restarted shard needs to go on. The cursor and the imports up to it
-- are written together, so a crash can only repeat imports, not lose them.
data SavedState = SavedState
  { stateHash :: !Text
    -- ^ Useless for any other build
  , hub :: !(Maybe Text)
  , cursor :: !ImportId
  , imports :: ![ImportedSequence]
  , pool :: !ImportPool
  , breaks :: !(Map Text BreakReport)
    -- ^ All that were found, for a hub that does not know them
  , unsentBreaks :: !(Set Text)
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

saveState :: FilePath -> Text -> ClusterEnv -> IO ()
saveState path stateHash cluster = do
  saved <- atomically $ do
    hub <- readTVar cluster.hubIdent
    cursor <- readTVar cluster.cursor
    imports <- toList <$> readTVar cluster.imports
    pool <- readTVar cluster.pool
    unsent <- readTVar cluster.collector.pending
    known <- Map.fromList . map (\k -> (k.report.breakId, k.report)) . Map.elems <$> readTVar cluster.collector.known
    -- unsent ones of another build are not among the known ones
    let breaks = Map.union known unsent
        unsentBreaks = Map.keysSet unsent
    pure SavedState {..}
  encodeFile (path <.> "tmp") saved
  renameFile (path <.> "tmp") path

-- | Says so if the state is of no use here.
restoreState :: FilePath -> Text -> ClusterEnv -> IO (Maybe String)
restoreState path stateHash cluster = do
  exists <- doesFileExist path
  if not exists then pure Nothing else decodeFileStrict' @SavedState path >>= \case
    Nothing -> pure $ Just $ "cannot read " <> path <> ", starting without it"
    Just saved | saved.stateHash /= stateHash -> do
      -- found is found; the hub has to hear of it whatever the build was
      let unsent = Map.restrictKeys saved.breaks saved.unsentBreaks
      atomically $ modifyTVar' cluster.collector.pending (<> unsent)
      pure $ Just $ "the saved state is of another build and is not used, except for "
        <> show (Map.size unsent) <> " breaks that the hub did not have yet"
    Just saved -> fmap (const Nothing) . atomically $ do
      writeTVar cluster.hubIdent saved.hub
      writeTVar cluster.cursor saved.cursor
      -- a shard that got its hash late may have some to check again already
      modifyTVar' cluster.imports (Seq.fromList saved.imports <>)
      writeTVar cluster.pool saved.pool
      -- not hit yet in this process
      modifyTVar' cluster.collector.known $ \known -> Map.union known $ Map.fromList
        [ (localKey b, KnownBreak { report = b, hits = 0, lastAt = b.foundAt }) | b <- Map.elems saved.breaks ]
      modifyTVar' cluster.collector.pending (<> Map.restrictKeys saved.breaks saved.unsentBreaks)

-- | Sequences this shard shared before the suite was updated, one list of
-- calls each. They have to earn their place again.
recheckFile :: FilePath
recheckFile = "recheck.json"

queueRechecks :: FilePath -> ClusterEnv -> IO ()
queueRechecks path cluster = do
  exists <- doesFileExist path
  when exists $ do
    old <- decodeFileStrict' path
    forM_ old $ \sequences -> atomically $ modifyTVar' cluster.imports (<> Seq.fromList
      [ ImportedSequence { number = 0, origin = cluster.conf.shard, handler = "", points = mempty, txs } | txs <- sequences ])
    removeFile path

-- | Write the state regularly.
saverLoop :: Env -> IO () -> IO ()
saverLoop env save = do
  forM_ env.cluster $ tryAny . createDirectoryIfMissing True . clusterStateDir env.cfg . (.conf)
  forever $ do
    threadDelay 5000000
    tryAny save >>= \case
      Left e -> pushCampaignEvent env $ Failure $ "cluster: cannot save the import cursor: " <> show e
      Right () -> pure ()
