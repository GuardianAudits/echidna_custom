{-# LANGUAGE RecordWildCards #-}

-- | Creation of the shard's state, checks before the start, and its line in
-- the status output.
module Echidna.Cluster.Setup
  ( mkClusterEnv
  , checkCluster
  , loadToken
  , clusterStateDir
  , clusterStatus
  , shardStats
  , buildReference
  , buildReferenceWith
  , hashInitialState
  ) where

import Control.Concurrent.STM
import Control.DeepSeq (force)
import Control.Exception (IOException, evaluate, try)
import Control.Monad.Reader (runReaderT)
import Data.ByteString qualified as BS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8', encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Version (showVersion)
import GHC.Clock (getMonotonicTime)
import Paths_echidna (version)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Text.Printf (printf)
import UnliftIO.Exception (tryAny)

import EVM.Dapp (DappInfo(..))
import EVM.Solidity (SolcContract(..))
import EVM.Types (VM(..), VMType(Concrete), keccak')
import EVM.Types qualified as EVM

import Echidna.Cluster.Minimizer (initialStateHash, minimizerProven)
import Echidna.Cluster.Points (newKnownPoints)
import Echidna.Cluster.Pool (ImportPool(..), emptyPool, poolCount)
import Echidna.Cluster.Protocol (BuildReference(..), ShardStats(..))
import Echidna.Cluster.Queue (emptyQueue, queueSize)
import Echidna.Cluster.Transport (HubAddress(..), isLoopback, parseHubAddress)
import Echidna.Transaction (callableContracts)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Cluster hiding (foreignShare, totalCalls)
import Echidna.Types.Cluster qualified as Cluster
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Coverage (coverageStats)
import Echidna.Types.Engine (engineName)
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Types.World (World(..))
import Echidna.Worker (pushCampaignEvent)

mkClusterEnv :: Env -> VM Concrete -> ClusterConf -> BreakCollector -> IO ClusterEnv
mkClusterEnv env vm conf collector = do
  -- exactly the calls 'genTx' can generate, in either priority class
  high <- callableContracts env env.world.highSignatureMap vm.env.contracts
  low <- case env.world.lowSignatureMap of
    Nothing -> pure []
    Just sigs -> callableContracts env sigs vm.env.contracts
  startedAt <- getMonotonicTime
  -- microseconds, so that a restarted shard does not reuse an id
  startedOn <- realToFrac <$> getPOSIXTime
  let firstOffer = round (startedOn * 1000000)
  let ownHandlers = Map.fromListWith Set.union
        [ (addr, Set.fromList (NE.toList sigs)) | (addr, sigs) <- high ++ low ]
  nextOfferId <- newTVarIO firstOffer
  knownPoints <- newKnownPoints env
  findings <- newTVarIO mempty
  attributed <- newTVarIO []
  candidates <- newTVarIO emptyQueue
  delayed <- newTVarIO []
  offered <- newTVarIO mempty
  wanted <- newTVarIO emptyQueue
  minimizing <- newTVarIO mempty
  pendingSequences <- newTVarIO mempty
  pendingAbandons <- newTVarIO mempty
  pendingMismatches <- newTVarIO mempty
  imports <- newTVarIO mempty
  pool <- newTVarIO emptyPool
  cursor <- newTVarIO 0
  hubIdent <- newTVarIO Nothing
  minimizerReserved <- newTVarIO 0
  minimizerCosts <- newTVarIO (0, 0)
  attributeNext <- newTVarIO False
  counters <- newTVarIO zeroCounters
  hubStatus <- newTVarIO Connecting
  stopping <- newTVarIO False
  pure ClusterEnv { initialVm = vm, .. }

-- | Everything that can be checked before the contracts are compiled.
checkCluster :: EConfig -> ClusterConf -> IO (Either String ())
checkCluster cfg conf | conf.isolated = pure $
  if | T.null conf.shard -> Left "shard must be set"
     | not cfg.campaignConf.coverageEnabled -> Left "breaks are collected with coverage on, as in a cluster"
     | otherwise -> Right ()
checkCluster cfg conf = do
  token <- loadToken conf.tokenFile
  pure $ do
    if T.null conf.hub || T.null conf.shard
      then Left "hub and shard must be set" else Right ()
    address <- parseHubAddress conf.hub
    if not address.secure && not (isLoopback address.host) && not conf.allowInsecure
      then Left "cluster.hub uses ws:// to another host. Use wss://, or set allowInsecure: true"
      else Right ()
    if not cfg.campaignConf.coverageEnabled
      then Left "a cluster shares coverage, so coverage must be on"
      else Right ()
    -- without a block every host would read the values of another moment
    if isJust cfg.rpcUrl && isNothing cfg.rpcBlock
      then Left "a cluster on a fork needs a fixed block, set rpcBlock"
      else Right ()
    if not minimizerProven && not conf.allowUnproven
      then Left $ "this build has only a placeholder for the sequence minimizer, which proves nothing. "
        <> "Set cluster.allowUnproven: true to share unproven sequences anyway"
      else Right ()
    _ <- token
    Right ()

-- | The shared token, from a file or from ECHIDNA_CLUSTER_TOKEN.
loadToken :: Maybe FilePath -> IO (Either String Text)
loadToken = \case
  Just path -> try (BS.readFile path) >>= \case
    Left (e :: IOException) -> pure $ Left $ "cannot read the cluster token: " <> show e
    Right bytes -> pure $ either (const $ Left "the cluster token is not UTF-8 text") validate (decodeUtf8' bytes)
  Nothing -> maybe (Left "no cluster token: set tokenFile or ECHIDNA_CLUSTER_TOKEN") (validate . T.pack)
    <$> lookupEnv "ECHIDNA_CLUSTER_TOKEN"
  where
    validate raw
      | T.length token < 16 = Left "the cluster token must have at least 16 characters"
      | otherwise = Right token
      where token = T.strip raw

clusterStateDir :: EConfig -> ClusterConf -> FilePath
clusterStateDir cfg conf = case (conf.stateDir, cfg.campaignConf.corpusDir) of
  (Just dir, _) -> dir
  (_, Just dir) -> dir </> "cluster"
  _ -> "echidna-cluster-" <> T.unpack conf.shard

-- | What the hub compares the initial states by. It needs the RPC, so it can
-- fail now and work later; what was fetched meanwhile is kept.
hashInitialState :: Env -> VM Concrete -> IO (Either Text Text)
hashInitialState env vm =
  either (Left . T.pack . show) id <$> tryAny (evaluate . force =<< runReaderT (initialStateHash vm) env)

buildReference :: Env -> VM Concrete -> IO BuildReference
buildReference env vm = hashInitialState env vm >>= buildReferenceWith env

buildReferenceWith :: Env -> Either Text Text -> IO BuildReference
buildReferenceWith env hashed = do
  stateHash <- case hashed of
    Right h -> pure (Just h)
    Left why -> do
      pushCampaignEvent env $ Failure $ "cluster: cannot hash the initial state: " <> T.unpack why
      pure Nothing
  pure BuildReference
    { stateHash
    -- a shard may have read its build from a copy, where the immutables can be
    -- missing, so their places count as well
    , buildHash = T.pack . show . keccak' . encodeUtf8 . T.pack $ show
        [ (hash, show kind, Map.toList c.immutableReferences)
        | (hash, (kind, c)) <- Map.toList env.dapp.solcByHash ]
    , chainId = T.pack . show <$> env.chainId
    , forkBlock = env.cfg.rpcBlock
    , echidnaVersion = T.pack (showVersion version)
    , coverageEdges = env.cfg.campaignConf.coverageEdges
    }

shardStats :: Env -> ClusterEnv -> IO ShardStats
shardStats env cluster = do
  (coverage, _) <- coverageStats env.coveragePoints env.coverageRefInit env.coverageRefRuntime
  atomically $ do
    counters <- readTVar cluster.counters
    pool <- readTVar cluster.pool
    importsWaiting <- length <$> readTVar cluster.imports
    candidatesWaiting <- queueSize <$> readTVar cluster.candidates
    findingsWaiting <- length <$> readTVar cluster.findings
    pure ShardStats
      { counters, coverage, importsWaiting, candidatesWaiting, findingsWaiting
      , totalCalls = Cluster.totalCalls counters
      , foreignShare = Cluster.foreignShare counters
      , pool = poolCount pool, poolExpired = pool.retired, poolEvicted = pool.evicted
      , engine = Just (engineName env.cfg.campaignConf.engine)
      }

-- | The cluster's part of the status line.
clusterStatus :: ClusterEnv -> IO String
clusterStatus cluster = atomically $ do
  status <- readTVar cluster.hubStatus
  c <- readTVar cluster.counters
  pool <- readTVar cluster.pool
  waiting <- length <$> readTVar cluster.imports
  findings <- length <$> readTVar cluster.findings
  candidates <- queueSize <$> readTVar cluster.candidates
  let percent part whole = if whole == 0 then 0 else 100 * fromIntegral part / fromIntegral whole :: Double
      total = Cluster.totalCalls c
  pure $ "hub: " <> (case status of
      Connecting -> "connecting"
      Connected -> "up"
      Disconnected _ -> "down"
      Refused why -> "REFUSED (" <> T.unpack why <> ")")
    <> printf ", foreign: %.1f%% (%d/%d calls)" (100 * Cluster.foreignShare c) c.foreignCalls (c.sequenceCalls - c.waits)
    <> printf ", imports: %d replayed (%.1f%% of calls), %d waiting" c.importsReplayed (percent c.importCalls total) waiting
    <> printf ", minimizer: %d ok, %d failed (%.1f%% of calls), %d waiting" c.minimized c.minimizeFailed
         (percent c.minimizerCalls total) (findings + candidates)
    <> printf ", pool: %d" (poolCount pool)
    <> printf ", imports used: %d, paid off: %d, drops: %d candidates, %d pool full" pool.used pool.paidOff c.candidatesDropped pool.evicted
    <> printf ", import mismatches: %d" c.importMismatches
