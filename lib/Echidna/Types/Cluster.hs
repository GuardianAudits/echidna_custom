{-# LANGUAGE DeriveAnyClass #-}

-- | Configuration and shared state of a shard: one Echidna process that
-- exchanges coverage and breaks with others through a hub.
module Echidna.Types.Cluster where

import Control.Concurrent.MVar (MVar)
import Control.Concurrent.STM (TVar)
import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.IORef (IORef)
import Data.List ((\\))
import Data.Map.Strict (Map)
import Data.Primitive.PrimArray (MutablePrimArray)
import Data.Sequence (Seq)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Exts (RealWorld)
import GHC.Generics (Generic)

import EVM.Solidity (CodeType)
import EVM.Types (Addr, VM, VMType(Concrete), W256)

import Echidna.Cluster.BreakKey (BreakKey, breakKey)
import Echidna.Cluster.Pool (ImportId, ImportPool)
import Echidna.Cluster.Queue (PriorityQueue)
import Echidna.Types.Coverage.PointId (CoveragePointId)
import Echidna.Types.Signature (SolSignature)
import Echidna.Types.Test (EchidnaTest)
import Echidna.Types.Tx (Tx)

-- * Configuration

data ClusterConf = ClusterConf
  { isolated :: !Bool
    -- ^ No hub: only collect breaks, the same way as in a cluster
  , hub :: !Text
    -- ^ wss://host:port, or ws://host:port on loopback
  , shard :: !Text
    -- ^ Unique name of this process in the cluster
  , tokenFile :: !(Maybe FilePath)
    -- ^ File with the shared token; ECHIDNA_CLUSTER_TOKEN when unset
  , caFile :: !(Maybe FilePath)
    -- ^ The only CA trusted for the hub; the system store when unset
  , stateDir :: !(Maybe FilePath)
    -- ^ Where the import cursor, pool and unsent breaks are kept
  , allowInsecure :: !Bool
    -- ^ Allow ws:// to a host that is not loopback
  , allowUnproven :: !Bool
    -- ^ Allow a build without the proving minimizer
  , warmup :: !Int
    -- ^ Seconds before the first offer
  , minimizerShare :: !Double
    -- ^ Largest share of all calls the minimizer may use
  , minimizerBudget :: !Int
    -- ^ Calls allowed for one minimization
  , importShare :: !Double
    -- ^ Largest share of all calls spent on replaying imports
  , poolProbability :: !Double
    -- ^ How often a generated sequence contains an import
  , mixProbability :: !Double
    -- ^ How often such an import is mixed into a sequence of the corpus,
    -- instead of being the start
  , importUses :: !Int
    -- ^ Generated sequences that get the same import, then it is dropped
  , poolSize :: !Int
  , candidateQueueSize :: !Int
  , importQueueSize :: !Int
  , maxReservations :: !Int
    -- ^ Offers and minimizations in progress at the same time
  , statsInterval :: !Int
    -- ^ Seconds between reports to the hub
  } deriving (Eq, Show)

instance FromJSON ClusterConf where
  parseJSON = parseClusterConf

-- | Not inlined: this package is built with -fspecialize-aggressively, and the
-- parser of the whole config is slow enough to compile without this part.
parseClusterConf :: Value -> Parser ClusterConf
parseClusterConf = withObject "cluster" $ \o -> do
    let unknown = map Key.toText (KeyMap.keys o) \\ clusterKeys
    unless (null unknown) $ fail $
      "unknown key(s) in cluster: " <> T.unpack (T.intercalate ", " unknown) <>
      (if "token" `elem` unknown
         then ". The token never goes into this file: use tokenFile or ECHIDNA_CLUSTER_TOKEN" else "")
    conf <- ClusterConf
      -- both can also come from the launcher
      <$> o .:? "isolated" .!= False
      <*> o .:? "hub" .!= ""
      <*> o .:? "shard" .!= ""
      <*> o .:? "tokenFile"
      <*> o .:? "caFile"
      <*> o .:? "stateDir"
      <*> o .:? "allowInsecure" .!= False
      <*> o .:? "allowUnproven" .!= False
      <*> o .:? "warmup" .!= 120
      <*> o .:? "minimizerShare" .!= 0.1
      <*> o .:? "minimizerBudget" .!= 2000
      <*> o .:? "importShare" .!= 0.1
      <*> o .:? "poolProbability" .!= 0.5
      <*> o .:? "mixProbability" .!= 1
      <*> o .:? "importUses" .!= 1
      <*> o .:? "poolSize" .!= 500
      <*> o .:? "candidateQueueSize" .!= 1000
      <*> o .:? "importQueueSize" .!= 200
      <*> o .:? "maxReservations" .!= 4
      <*> o .:? "statsInterval" .!= 30
    let inUnit name x = unless (x >= 0 && x <= 1) $ fail $ "cluster." <> name <> " must be between 0 and 1"
        positive name x = unless (x > 0) $ fail $ "cluster." <> name <> " must be positive"
    inUnit "minimizerShare" conf.minimizerShare
    inUnit "importShare" conf.importShare
    inUnit "poolProbability" conf.poolProbability
    inUnit "mixProbability" conf.mixProbability
    positive "minimizerBudget" conf.minimizerBudget
    positive "importUses" conf.importUses
    positive "poolSize" conf.poolSize
    positive "candidateQueueSize" conf.candidateQueueSize
    positive "importQueueSize" conf.importQueueSize
    positive "maxReservations" conf.maxReservations
    positive "statsInterval" conf.statsInterval
    unless (conf.warmup >= 0) $ fail "cluster.warmup must not be negative"
    unless (T.null conf.shard || validShardName conf.shard) $
      fail "cluster.shard must be 1 to 64 letters, digits, '-', '_' or '.', and not start with '.'"
    pure conf
{-# NOINLINE parseClusterConf #-}

clusterKeys :: [Text]
clusterKeys =
  [ "isolated", "hub", "shard", "tokenFile", "caFile", "stateDir", "allowInsecure", "allowUnproven"
  , "warmup", "minimizerShare", "minimizerBudget", "importShare", "poolProbability", "mixProbability"
  , "importUses", "poolSize", "candidateQueueSize", "importQueueSize", "maxReservations"
  , "statsInterval" ]

-- | Shard names end up in file names on the hub.
validShardName :: Text -> Bool
validShardName name =
  not (T.null name) && T.length name <= 64 && not ("." `T.isPrefixOf` name) && T.all ok name
  where ok c = c `elem` ['a'..'z'] || c `elem` ['A'..'Z'] || c `elem` ['0'..'9'] || c `elem` ("-_." :: String)

-- * Exchanged data

type ShardName = Text

-- | Chosen by the shard, unique over its restarts.
type OfferId = Int

-- | A sequence cut right after a call that found new coverage.
data Candidate = Candidate
  { txs :: ![Tx]
  , target :: !Int
    -- ^ Index of that call, the last one
  , points :: !(Set CoveragePointId)
    -- ^ What it found
  , handler :: !Text
  , foundAfter :: !Double
    -- ^ Seconds since the start of the campaign
  } deriving (Eq, Show)

-- | An executed sequence that found something, up to the last call that did.
-- Which points, and which call reached them first, takes a replay to tell.
data Finding = Finding
  { txs :: ![Tx]
  , gained :: ![Int]
    -- ^ The calls that found something when it ran; empty if not known
  , before :: ![VM Concrete]
    -- ^ The state before each of those, so that only they are replayed. They
    -- share nearly everything with each other.
  , foundAt :: !Double
    -- ^ POSIX time
  , foreignPrefix :: !(Maybe (ImportId, Int))
    -- ^ The import it starts with, and that one's length
  , rechecks :: !Bool
    -- ^ Shared before a sync, on another build
  }

-- | New points and the call that was the first to reach them, for the record.
data AttributedPoints = AttributedPoints
  { at :: !Double
  , imported :: !(Maybe ImportId)
  , prefix :: !Int
  , index :: !Int
  , points :: !(Set CoveragePointId)
  } deriving (Eq, Show)

-- | A sequence accepted by the hub and sent on to the other shards.
data ImportedSequence = ImportedSequence
  { number :: !ImportId
  , origin :: !ShardName
  , handler :: !Text
  , points :: !(Set CoveragePointId)
    -- ^ What the last call is proven to reach
  , txs :: ![Tx]
  } deriving (Eq, Show)

-- | A minimized sequence that waits for the hub's answer.
data ProvenSequence = ProvenSequence
  { handler :: !Text
  , points :: !(Set CoveragePointId)
  , txs :: ![Tx]
  , certificate :: !Value
  } deriving (Eq, Show)

-- | A call that failed an assertion, or another falsified test.
data BreakReport = BreakReport
  { breakId :: !Text
    -- ^ Digest of shard, handler and sequence
  , handler :: !Text
    -- ^ Signature of the handler, or name of the property
  , reason :: !(Maybe Text)
    -- ^ Text of the failed assertion, with the compared values; none when it
    -- cannot be told, which is not the same as all such breaks being equal
  , outcome :: !Text
    -- ^ Panic or revert text of the last call, too coarse to tell breaks apart
  , logs :: ![Text]
    -- ^ All events of the last call, also those that a revert undid
  , foundAt :: !Double
    -- ^ POSIX seconds
  , foundHow :: !(Maybe Text)
    -- ^ The kind of the worker, and whether it replayed a file. A shard with
    -- one kind, or from before there were kinds, does not say
  , txs :: ![Tx]
    -- ^ The full sequence, not minimized
  } deriving (Eq, Show)

reportKey :: BreakReport -> BreakKey
reportKey b = breakKey b.handler b.reason b.breakId

-- | What a failed call says about its failure.
data FailedCall = FailedCall
  { reason :: !(Maybe Text)
  , outcome :: !Text
  , logs :: [Text]
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | How often a shard hit a break. A total since its process started, so that
-- it can be sent again without being counted twice.
data BreakHits = BreakHits
  { group :: !Text
  , hits :: !Int
  , lastAt :: !Double
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | An import whose last call did not reach what its offer promised.
data MismatchReport = MismatchReport
  { number :: !ImportId
  , missing :: !Int
  , promised :: !Int
  , detail :: !Text
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- * Runtime state

-- | How a sequence came about; decides what its coverage may be used for.
data SequenceOrigin
  = Generated
  | FromPool !ImportId !Int
    -- ^ Generated, with this import in it; the calls after the import start at
    -- the given position
  | StartupCorpus
  | FromHub !(IORef (Maybe (VM Concrete)))
    -- ^ First replay of an import; receives the state before the last call

data Counters = Counters
  { sequenceCalls :: !Int
    -- ^ Calls in executed sequences, import replays included
  , foreignCalls :: !Int
    -- ^ Those to handlers this shard does not generate
  , importCalls :: !Int
    -- ^ Calls spent on first replays of imports, checks included
  , checkCalls :: !Int
    -- ^ Repeated last calls that check what an import reaches
  , minimizerCalls :: !Int
    -- ^ Replays that attribute points to calls, and minimizations
  , importsReplayed :: !Int
  , rechecked :: !Int
    -- ^ Own sequences from another build, replayed to be proven again
  , recheckedEmpty :: !Int
    -- ^ Those that gave no points: they fail now, or others gave them already
  , importMismatches :: !Int
  , importsInvalid :: !Int
    -- ^ Imports that call a contract this shard does not have, or that are too
    -- long to be continued
  , minimized :: !Int
  , minimizeFailed :: !Int
  , accepted :: !Int
    -- ^ Own sequences the hub took
  , candidatesDropped :: !Int
  , foreignOnlySequences :: !Int
    -- ^ Sequences kept out of the corpus: only foreign handlers found something
  , shrinkCalls :: !Int
    -- ^ Estimated calls spent on shrinking breaks, not part of 'totalCalls'
  , foreignShrinkCalls :: !Int
  , waits :: !Int
    -- ^ Entries of executed sequences that only pass time. Part of
    -- 'sequenceCalls', as they count towards the limits, but not of the share
    -- of foreign calls.
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

zeroCounters :: Counters
zeroCounters = Counters 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0

-- | Every call this shard executed for fuzzing, replaying and minimizing.
totalCalls :: Counters -> Int
totalCalls c = c.sequenceCalls + c.checkCalls + c.minimizerCalls

-- | Share of the calls in executed sequences that went to foreign handlers.
foreignShare :: Counters -> Double
foreignShare c
  | calls <= 0 = 0
  | otherwise = fromIntegral c.foreignCalls / fromIntegral calls
  where calls = c.sequenceCalls - c.waits

type Bitmap = MutablePrimArray RealWorld Int

-- | A copy of the coverage bitmaps (of each unit: depths and results, edges)
-- with the points that are dealt with: found before the campaign, attributed
-- to a call, or received from the hub. What the live bitmaps have beyond it
-- still has to be attributed.
newtype KnownPoints = KnownPoints (MVar (Map (CodeType, W256) (Bitmap, Bitmap)))

data KnownBreak = KnownBreak
  { report :: !BreakReport
    -- ^ The first one
  , hits :: !Int
    -- ^ In this process
  , lastAt :: !Double
  }

-- | The breaks of this process. Also used without a hub, to have the breaks of
-- isolated runs counted in the same way.
data BreakCollector = BreakCollector
  { shard :: !ShardName
  , initialVm :: !(VM Concrete)
  , handlerTests :: !(Map (Addr, ByteString) EchidnaTest)
    -- ^ By contract and selector, for the handlers of all shards
  , anyAssertion :: !(Maybe EchidnaTest)
    -- ^ For all other calls
  , known :: !(TVar (Map BreakKey KnownBreak))
  , pending :: !(TVar (Map Text BreakReport))
    -- ^ Not acknowledged yet
  , toMinimize :: !(TVar (Seq BreakReport))
  , pendingMinimized :: !(TVar (Map Text ([Tx], Value)))
    -- ^ By the id of the break
  , executed :: !(TVar Int)
    -- ^ Calls in executed sequences
  , replayed :: !(TVar Int)
    -- ^ Calls spent on minimizing breaks
  }

data HubStatus
  = Connecting
  | Connected
  | Disconnected !Text
  | Refused !Text
  deriving (Eq, Show)

-- | State shared by the workers and the network thread. Workers only run short
-- STM transactions on it and never wait for the network.
data ClusterEnv = ClusterEnv
  { conf :: !ClusterConf
  , initialVm :: !(VM Concrete)
  , ownHandlers :: !(Map Addr (Set SolSignature))
    -- ^ What this shard generates, by deployed contract
  , startedAt :: !Double
    -- ^ Monotonic seconds
  , startedOn :: !Double
    -- ^ The same moment as POSIX time
  , nextOfferId :: !(TVar OfferId)
  , knownPoints :: !KnownPoints
  , findings :: !(TVar (Seq Finding))
    -- ^ Waiting for the background thread to attribute their points
  , attributed :: !(TVar [AttributedPoints])
    -- ^ Waiting to be written to the log, newest first
  , candidates :: !(TVar (PriorityQueue Candidate))
  , delayed :: !(TVar [(Double, Candidate)])
    -- ^ Points reserved by another shard: offer again after this time, in case
    -- that shard does not deliver
  , offered :: !(TVar (Map OfferId Candidate))
    -- ^ Sent, not answered
  , wanted :: !(TVar (PriorityQueue (OfferId, Candidate)))
    -- ^ Waiting for the minimizer, most wanted points first
  , minimizing :: !(TVar (Set OfferId))
  , pendingSequences :: !(TVar (Map OfferId ProvenSequence))
    -- ^ Waiting for the hub to take them; survives reconnects
  , pendingAbandons :: !(TVar (Map OfferId Text))
  , collector :: !BreakCollector
  , pendingMismatches :: !(TVar (Seq MismatchReport))
  , imports :: !(TVar (Seq ImportedSequence))
    -- ^ Received, not replayed yet
  , pool :: !(TVar ImportPool)
  , cursor :: !(TVar ImportId)
    -- ^ Highest import received
  , hubIdent :: !(TVar (Maybe Text))
    -- ^ Identity of the hub the cursor belongs to
  , minimizerReserved :: !(TVar Int)
    -- ^ Calls promised to running minimizations
  , minimizerCosts :: !(TVar (Int, Int))
    -- ^ Finished minimizations and the calls they took
  , attributeNext :: !(TVar Bool)
    -- ^ Whose turn it is in the background thread
  , counters :: !(TVar Counters)
  , hubStatus :: !(TVar HubStatus)
  , stopping :: !(TVar Bool)
  }
