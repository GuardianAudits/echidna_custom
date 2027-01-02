module Echidna.Types.Config where

import Control.Concurrent.STM (TChan)
import Data.ByteString (ByteString)
import Data.Aeson (FromJSON(..), withText)
import Data.Aeson.Key (Key)
import Data.IORef (IORef, atomicModifyIORef', readIORef, writeIORef)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (isJust)
import Data.Primitive.PrimVar (PrimVar)
import Data.Set (Set)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (LocalTime)
import Data.Vector (Vector)
import Data.Word (Word64)
import GHC.Exts (RealWorld)

import EVM.Dapp (DappInfo)
import EVM.Fetch qualified as Fetch
import EVM.Solidity (SourceCache)
import EVM.Types (Addr, Contract, W256)

import Echidna.SourceAnalysis.Slither (SlitherInfo)
import Echidna.SourceMapping (CodehashMap)
import Echidna.Types.Evm2 (Evm2)
import Echidna.Types.Cache
import Echidna.Types.Campaign (CampaignConf, strategyFor)
import Echidna.Types.Cluster (BreakCollector, ClusterConf, ClusterEnv)
import Echidna.SourceAnalysis.Literals (ProjectCode)
import Echidna.Types.Core (CoreKind(..), isMedusish)
import Echidna.Types.SavedState (StartPool)
import Echidna.Types.Corpus (Corpus, corpusSize)
import Echidna.Types.Coverage (CoverageMap, CovSlot)
import Echidna.Types.Errors (ErrorState)
import Echidna.Types.Feedback (Strategy)
import Echidna.Types.HevmQueue (HevmQueue)
import Echidna.Types.InterWorker (Bus)
import Echidna.Types.Signature (SolCall)
import Echidna.Types.Solidity (SolConf)
import Echidna.Types.Stored (CoreSlotExtrema)
import Echidna.Types.Test (TestConf, EchidnaTest)
import Echidna.Types.Tx (Tx, TxConf)
import Echidna.Types.Worker (CampaignEvent)
import Echidna.Types.World (World)

data MCPTransport = MCPHttp | MCPUnix | MCPStdio deriving (Show, Eq)

instance FromJSON MCPTransport where
  parseJSON = withText "MCPTransport" $ \t ->
    case T.toLower t of
      "http" -> pure MCPHttp
      "unix" -> pure MCPUnix
      "stdio" -> pure MCPStdio
      _ -> fail "invalid mcp.transport (expected http|unix|stdio)"

data MCPConf = MCPConf
  { enabled    :: Bool
  , transport  :: MCPTransport
  , host       :: Text
  , port       :: Int
  , socketPath :: FilePath
  , maxEvents  :: Int
  , maxReverts :: Int
  , maxTxs     :: Int
  , maxReproducerArtifacts :: Int
  , maxReproducerTxs      :: Int
  , reproducerEventsLimit  :: Int
  , reproducerResultTTLMinutes :: Int
  , includeCallData        :: Bool
  , maxReproducerJsonBytes :: Int
  , maxRequestBytes        :: Int
  } deriving (Show, Eq)

validateMCPConf :: MCPConf -> Either String MCPConf
validateMCPConf conf
  | not conf.enabled = Right conf
  | conf.transport == MCPHttp = Right conf
  | otherwise = Left $ "mcp.transport=" <> show conf.transport <> " is parsed but not implemented"

defaultMCPConf :: MCPConf
defaultMCPConf = MCPConf
  { enabled = False
  , transport = MCPHttp
  , host = "127.0.0.1"
  , port = 9001
  , socketPath = "/tmp/echidna.mcp.sock"
  , maxEvents = 5000
  , maxReverts = 1000
  , maxTxs = 1000
  , maxReproducerArtifacts = 5000
  , maxReproducerTxs = 128
  , reproducerEventsLimit = 500
  , reproducerResultTTLMinutes = 120
  , includeCallData = False
  , maxReproducerJsonBytes = 256000
  , maxRequestBytes = 65536
  }

data OperationMode = Interactive | NonInteractive OutputFormat deriving (Show, Eq)
data OutputFormat = Text | JSON | None deriving (Show, Eq)
data UIConf = UIConf { maxTime       :: Maybe Int
                     , operationMode :: OperationMode
                     }

-- | An address involved with a 'Transaction' is either the sender, the recipient, or neither of those things.
data Role = Sender | Receiver

-- | Rules for pretty-printing addresses based on their role in a transaction.
type Names = Role -> Addr -> String

-- | Our big glorious global config type, just a product of each local config.,
data EConfig = EConfig
  { campaignConf :: CampaignConf
  , namesConf :: Names
  , solConf :: SolConf
  , testConf :: TestConf
  , txConf :: TxConf
  , uiConf :: UIConf
  , mcpConf :: MCPConf
  , clusterConf :: Maybe ClusterConf
    -- ^ Exchange coverage and breaks with other processes; off when absent

  , allEvents :: Bool
  , rpcUrl :: Maybe Text
  , fallbackRpcUrls :: [Text]
  , rpcBlock :: Maybe Word64
  , etherscanApiKey :: Maybe Text
  , projectName :: Maybe Text
  , disableOnchainSources :: Bool
  }

instance Read OutputFormat where
  readsPrec _ =
    \case 't':'e':'x':'t':r -> [(Text, r)]
          'j':'s':'o':'n':r -> [(JSON, r)]
          'n':'o':'n':'e':r -> [(None, r)]
          _ -> []


data EConfigWithUsage = EConfigWithUsage
  { econfig   :: EConfig
  , badkeys   :: Set Key
  , unsetkeys :: Set Key
  }

data InitialCorpusReplayState
  = InitialCorpusReplayComplete
  | InitialCorpusReplayIncomplete !Int
  deriving (Eq, Show)

resetInitialCorpusReplayState :: IORef InitialCorpusReplayState -> Int -> IO ()
resetInitialCorpusReplayState ref pendingWorkers =
  writeIORef ref $
    if pendingWorkers <= 0
      then InitialCorpusReplayComplete
      else InitialCorpusReplayIncomplete pendingWorkers

markInitialCorpusReplayWorkerComplete :: IORef InitialCorpusReplayState -> IO ()
markInitialCorpusReplayWorkerComplete ref =
  atomicModifyIORef' ref $ \case
    InitialCorpusReplayComplete -> (InitialCorpusReplayComplete, ())
    InitialCorpusReplayIncomplete pending
      | pending <= 1 -> (InitialCorpusReplayComplete, ())
      | otherwise -> (InitialCorpusReplayIncomplete (pending - 1), ())

initialCorpusReplayComplete :: IORef InitialCorpusReplayState -> IO Bool
initialCorpusReplayComplete ref = do
  state <- readIORef ref
  pure $ case state of
    InitialCorpusReplayComplete -> True
    InitialCorpusReplayIncomplete _ -> False

-- | Contracts of the fork, as hevm needs them, with the answer of the RPC they
-- were made from. Decoding the code of one makes millions of objects, so every
-- sequence that touches a contract has to share it.
type ForkContracts = IORef (Map Addr (Fetch.RPCContract, Contract))

-- | The lines of each file that can be executed
type RunnableLines = Map FilePath (Set Int)

-- | What all threads of a campaign share, made by 'Echidna.mkEnv'. Each section names the
-- modules that write to its references; the others only read them.
data Env = Env
  {
  -- === Config and setup. Nobody writes here once the campaign runs, except to the memos at
  -- the end: 'Echidna.SourceMapping', 'Echidna.ContractName' and 'Echidna.Onchain'.
    cfg :: EConfig
  , dapp :: DappInfo
  , sourceCache :: SourceCache
  , runnableLines :: RunnableLines
    -- ^ of all contracts; lazy: computed by the first report that needs it

  , projectCode :: ProjectCode
    -- ^ Numbers and strings of the sources, for 'Foundry' workers and 'sourceNumbers',
    -- else empty. Lazy: read when the first of them needs it
  , slitherInfo :: Maybe SlitherInfo
  , world :: World
  , chainId :: Maybe W256

  -- | Whether stdout supports ANSI escape codes. Detected once at startup;
  -- false when output is redirected to a file or pipe so traces can be
  -- saved without unrenderable color codes.
  , useColor :: Bool
  -- | Until setUp has ended, when there are 'Foundry' workers: the storage slots
  -- that were read, with their contract. See 'Echidna.Solidity.loadSpecified'
  , slotsRead :: Maybe (IORef (Set (Addr, W256)))
  , codehashMap :: CodehashMap
  , contractNameCache :: IORef ContractNameCache
  , fetchSession :: Fetch.Session
  , forkContracts :: ForkContracts

  -- === Coverage. Written by 'Echidna.Exec' and 'Echidna.Evm2'.
  , coverageRefInit :: IORef CoverageMap
  , coverageRefRuntime :: IORef CoverageMap
  -- | Number of covered pcs across both coverage maps, bumped when a pc's
  -- depth word goes from zero to non-zero. Lets status lines and events skip
  -- rescanning every coverage array.
  , coveragePoints :: PrimVar RealWorld Int
  -- | Number of distinct jump edges seen, when `coverageEdges` is on.
  , coverageEdgePoints :: PrimVar RealWorld Int
  -- | Payload budget for hit-count state (see 'HitCountsMode') and the bytes
  -- reserved from it so far.
  , hitCountBudget :: Int
  , hitCountUsed :: PrimVar RealWorld Int
  -- | Per-agent coverage slots, indexed by 'WorkerState.covSlot'. Allocated
  -- once in 'mkEnv'; see 'CovSlot'.
  , coverageSlots :: Vector CovSlot
  -- | The extra slot used for deployment-time coverage, outside any agent.
  , deploymentSlot :: CovSlot

  -- === Corpora and the pool of saved states. Written by 'Echidna.Execution' and 'Echidna.Feedback';
  -- 'Echidna.Prune' and 'Echidna.MCP' change the corpora too, 'Echidna.Agent.Fuzzer' and 'Echidna.UI'
  -- the state of the replay.
  , corpusRef :: IORef Corpus
    -- ^ of the 'Echidna' workers and of everything that is not a fuzz worker
  , otherCorpora :: Map CoreKind (IORef Corpus)
    -- ^ of the other kinds, see 'corpusFor'. That of 'Foundry' has what they found that is
    -- new to all. They fuzz with another corpus, which only the core has.
  , starts :: Maybe (IORef StartPool)
    -- ^ With workers of 'isDeep' kinds: states that kept sequences of all workers left
  , initialCorpusReplayRef :: IORef InitialCorpusReplayState
  , replayedCalls :: IORef (Map Tx Tx)
    -- ^ While the start corpus is replayed: the calls of what was kept, see
    -- 'Echidna.Execution.shareCalls'

  -- === Feedback and interactions. Written by 'Echidna.Execution' and 'Echidna.Feedback'.
  , strategies :: !(Map CoreKind Strategy)
    -- ^ What the feedback of the campaign means for each kind of worker, made once. Read it with
    -- 'strategyOf'
  , seenInteractions :: IORef (Set (CoreKind, Text, Addr))
    -- ^ Seen (coreKind, function, active contract) storage-writing triples when contractInteractions is on
  , sharedWholeCalls :: IORef (Set SolCall)
    -- ^ Novel interaction calls shared across dictionary-filling workers
  , lastSharedPoints :: IORef Int
    -- ^ Highest global coverage points seen, for post-warmup frontier cross-pollination across deep cores
  , slotExtrema :: IORef (Map CoreKind CoreSlotExtrema)
    -- ^ For each kind of worker the lowest and highest orders of magnitude of storage slots
  , storedStatsEnabled :: !Bool
    -- ^ Whether the workers count what they do with stored numbers: with
    -- @ECHIDNA_STORED_STATS=1@ in the environment. For measurements, not a setting

  -- === Engines, tests and confirmations. The tests are written by 'Echidna.Execution',
  -- 'Echidna.Shorten' and 'Echidna.Agent.Symbolic', the rest by the modules named there.

  -- | The fast engine, when the campaign uses it. Replays with their own
  -- coverage maps must not have it: it reports each place only once.
  -- Written by 'Echidna.Evm2'.
  , evm2 :: Maybe Evm2
  , testRefs :: [IORef EchidnaTest]
  , foundryInvariants, medusishInvariants :: [(IORef EchidnaTest, ByteString)]
    -- ^ Those of 'testRefs' that these workers ask after calls, each with the
    -- calldata of the question. Made once: they ask often
  , foundBy :: Maybe (IORef [((CoreKind, IORef EchidnaTest), (Int, Maybe CoreKind))])
    -- ^ With several kinds of workers, or medusish ones: which kind met the failure of
    -- which test, after how many calls of the worker, and who left the state of the
    -- pool that the sequence began at, see "Echidna.FoundBy"
  , hevmQueue :: Maybe HevmQueue
    -- ^ What hevm has to run while workers go on, see 'Echidna.Shorten.withThreads'

  -- === Diagnostics and RPC. Each counter has one writer.

  -- | Shared between all workers. Events are fairly rare so contention is
  -- minimal. Everybody writes to it, with 'Echidna.Worker.pushCampaignEvent'.
  , eventQueue :: TChan (LocalTime, CampaignEvent)
  -- | How many calls hevm could not run, see 'Echidna.Exec.unlessHevmStops'.
  , hevmStopped :: IORef Int
  -- | How often a call had to wait because no RPC answered, see
  -- 'Echidna.Onchain.fetchWithFallbacks'. The call is not over then: its worker asks again
  -- until one answers.
  , rpcWaits :: IORef Int
  -- | The errors that nobody expected, see 'Echidna.Errors.noteUnexpectedError'.
  , unexpectedErrors :: IORef ErrorState
  -- | The clock for these, in nanoseconds. It only goes up. Tests have one of their own.
  , errorClock :: IO Word64
  -- | Ends the campaign for this reason: the first one counts, and the report at the end still
  -- comes. Any thread can call it. Written once, by 'Echidna.UI.campaign'; before, and where no
  -- campaign runs, it does nothing.
  , abortCampaign :: IORef (String -> IO ())

  -- === Cluster and MCP. 'Echidna.Execution' and 'Echidna.MCP' send over the bus. The rest is
  -- made by 'Echidna.prepareContract' and written by the modules of "Echidna.Cluster"; breaks
  -- come from 'Echidna.Execution', and 'Echidna.FoundryRuns' counts the calls.
  , bus :: Bus
  -- | Set when this process is a shard of a cluster.
  , cluster :: Maybe ClusterEnv
  -- | Set in a cluster, and for a run whose breaks are compared with one.
  , breakCollector :: Maybe BreakCollector
  }

-- | The corpus that all workers of a kind share.
corpusFor :: Env -> CoreKind -> IORef Corpus
corpusFor env = \case
  Echidna -> env.corpusRef
  kind -> env.otherCorpora Map.! kind

-- | What the feedback of the campaign means for workers of this kind.
strategyOf :: Env -> CoreKind -> Strategy
strategyOf env kind = Map.findWithDefault (strategyFor env.cfg.campaignConf (isJust env.starts) kind) kind env.strategies

-- | The tests that workers of this kind ask after calls.
invariantsOf :: Env -> CoreKind -> [(IORef EchidnaTest, ByteString)]
invariantsOf env = \case
  Foundry -> env.foundryInvariants
  kind | isMedusish kind -> env.medusishInvariants
       | otherwise -> []

-- | How many sequences the corpora of all kinds have together.
totalCorpusSize :: Env -> IO Int
totalCorpusSize env = sum <$> traverse (fmap corpusSize . readIORef . corpusFor env) [minBound ..]
