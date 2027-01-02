module Echidna.Types.Campaign where

import Control.Concurrent (ThreadId)
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8, Word16)
import GHC.Conc (numCapabilities)

import EVM.Solvers (Solver(..))
import EVM.ABI (AbiValue(..))

import Echidna.ABI (GenDict, emptyDict)
import Echidna.LogicalCoverage.Types (LogicalCoverage, emptyLogicalCoverage)
import Echidna.Types
import Echidna.Types.Core (CoreKind(..), DictionaryLimits, FoundryRuns, HowMany, Rules(..), rulesOf)
import Echidna.Types.Engine (Engine)
import Echidna.Types.Feedback (FeedbackConf, Strategy(..), ppFeedbackSummary, resolveStrategy)
import Echidna.Types.SavedState (Beginning)
import Echidna.Types.Coverage (CoverageFileType, HitCountsMode)
import Echidna.Types.Stored (StoredConf(..), StoredPool, StoredStats, emptyStoredPool)
import Echidna.Types.Tx (TxResult(..))

-- | Maximum number of functions that can be sampled simultaneously.
maxSampledFunctions :: Int
maxSampledFunctions = 10

-- | Maximum number of recent revert entries kept per sampled function.
maxRecentReverts :: Int
maxRecentReverts = 5

-- | Per-function sampling state. Updated on the fuzzer hot path so all
-- fields must be strict to avoid retaining sampled call histories.
data SampleStats = SampleStats
  { sampleCalls         :: !Int
    -- ^ Total calls observed.
  , sampleReverts       :: !Int
    -- ^ Total calls that did not return successfully.
  , sampleReturnRange   :: !(Maybe (AbiValue, AbiValue))
    -- ^ Min/max of the decoded return value (only tracked for functions
    -- with a single numeric return type known via 'GenDict.rTypes').
  , sampleRecentReverts :: ![Text]
    -- ^ Last 'maxRecentReverts' revert summaries, newest first.
  } deriving Show

emptySampleStats :: SampleStats
emptySampleStats = SampleStats 0 0 Nothing []

-- | Total comparison for the subset of 'AbiValue' kinds that have a natural
-- ordering. Returns 'Nothing' for anything else (e.g. bytes, strings, tuples,
-- arrays).
abiCompare :: AbiValue -> AbiValue -> Maybe Ordering
abiCompare (AbiUInt _ a)  (AbiUInt _ b)  = Just (compare a b)
abiCompare (AbiInt  _ a)  (AbiInt  _ b)  = Just (compare a b)
abiCompare (AbiAddress a) (AbiAddress b) = Just (compare a b)
abiCompare (AbiBool a)    (AbiBool b)    = Just (compare a b)
abiCompare _ _ = Nothing

-- | Apply one observed call (its result kind, possibly decoded return value,
-- function name, and args) to an existing 'SampleStats' record. Pure so
-- it can be unit tested without constructing 'VMResult' values.
applySampleEvent
  :: TxResult       -- ^ Result kind from 'getResult'.
  -> Maybe AbiValue -- ^ Decoded return value, if available and a known type.
  -> Text           -- ^ Function name (used in revert summary).
  -> [AbiValue]     -- ^ Call args (used in revert summary).
  -> SampleStats
  -> SampleStats
applySampleEvent result decoded fname args stats =
  let isSuccess = result `elem` [ReturnTrue, ReturnFalse, Stop]
      !range' = case decoded of
        Just v  -> updateRange v stats.sampleReturnRange
        Nothing -> stats.sampleReturnRange
  in if isSuccess
     then stats { sampleCalls       = stats.sampleCalls + 1
                , sampleReturnRange = range'
                }
     else
       let !summary = revertSummary fname args result
       in stats { sampleCalls         = stats.sampleCalls + 1
                , sampleReverts       = stats.sampleReverts + 1
                , sampleRecentReverts = take maxRecentReverts
                                          (summary : stats.sampleRecentReverts)
                }
  where
    revertSummary fname' args' r =
      let argStr = T.intercalate "," (map (T.pack . show) args')
      in fname' <> "(" <> argStr <> "): " <> T.pack (show r)

    updateRange v Nothing = Just (v, v)
    updateRange v (Just (lo, hi)) =
      let lo' = case abiCompare v lo of Just Prelude.LT -> v; _ -> lo
          hi' = case abiCompare v hi of Just Prelude.GT -> v; _ -> hi
      in Just (lo', hi')

-- | Combine two per-function 'SampleStats' (typically from different
-- workers). Counts are summed, ranges are widened, recent reverts are
-- concatenated and capped at 'maxRecentReverts'.
mergeSampleStats :: SampleStats -> SampleStats -> SampleStats
mergeSampleStats a b = SampleStats
  { sampleCalls         = a.sampleCalls + b.sampleCalls
  , sampleReverts       = a.sampleReverts + b.sampleReverts
  , sampleReturnRange   = mergeRange a.sampleReturnRange b.sampleReturnRange
  , sampleRecentReverts = take maxRecentReverts
                            (a.sampleRecentReverts ++ b.sampleRecentReverts)
  }
  where
    mergeRange Nothing x = x
    mergeRange x Nothing = x
    mergeRange (Just (loA, hiA)) (Just (loB, hiB)) =
      let lo = case abiCompare loA loB of Just Prelude.GT -> loB; _ -> loA
          hi = case abiCompare hiA hiB of Just Prelude.LT -> hiB; _ -> hiA
      in Just (lo, hi)

-- | Configuration for running an Echidna 'Campaign'.
data CampaignConf = CampaignConf
  { testLimit          :: Int
    -- ^ Maximum number of function calls to execute while fuzzing
  , stopOnFail         :: Bool
    -- ^ Whether to stop the campaign immediately if any property fails
  , seqLen             :: Int
    -- ^ Number of calls between state resets (e.g. \"every 10 calls,
    -- reset the state to avoid unrecoverable states/save memory\"
  , shrinkLimit        :: Int
    -- ^ Maximum number of candidate sequences to evaluate while shrinking
  , coverageEnabled    :: Bool
    -- ^ Whether to collect coverage. When off, Echidna executes transactions
    -- without instrumentation (and goes faster) and keeps no corpus feedback.
  , hitCounts          :: HitCountsMode
    -- ^ Whether to keep per-line execution counts alongside coverage
  , coverageEdges      :: Bool
    -- ^ Whether taken jumps (source pc, target pc) also count as coverage,
    -- so a new path through already covered code keeps its sequence
  , seed               :: Maybe Int
    -- ^ Seed used for the generation of random transactions
  , dictFreq           :: Float
    -- ^ Frequency for the use of dictionary values in the random transactions
  , corpusDir          :: Maybe FilePath
    -- ^ Directory to load and save lists of transactions
  , coverageDir        :: Maybe FilePath
    -- ^ Directory to save coverage reports
  , mutConsts          :: MutationConsts Integer
    -- ^ Mutation constants for fuzzing
  , coverageFormats    :: [CoverageFileType]
    -- ^ List of file formats to save coverage reports
  , coverageExcludes   :: [Text]
    -- ^ List of glob patterns for files/directories to exclude from coverage reports
  , coverageLineHits :: Bool
    -- ^ Whether to include per-line hit counts in coverage outputs.
  , workers            :: Maybe Word8
    -- ^ Number of fuzzing workers
  , serverPort         :: Maybe Word16
    -- ^ Server-Sent Events HTTP port number, if missing server is not ran
  , symExec            :: Bool
    -- ^ Whether to add an additional symbolic execution worker
  , symExecSMTSolver   :: Solver
    -- ^ SMT solver to use for symbolic execution.
    -- Supported solvers: "cvc5", "z3" and "bitwuzla"
  , symExecTargets     :: [Text]
    -- ^ List of target functions for symbolic execution.
    -- If this is empty, all functions are considered targets.
  , symExecTimeout     :: Int
    -- ^ Timeout for symbolic execution SMT solver queries.
    -- Only relevant if symExec is True
  , symExecNSolvers    :: Int
    -- ^ Number of SMT solvers used in symbolic execution.
    -- Only relevant if symExec is True
  , symExecMaxIters    :: Integer
    -- ^ Number of times we may revisit a particular branching point.
    -- Only relevant if symExec is True
  , symExecAskSMTIters :: Integer
    -- ^ Number of times we may revisit a particular branching point
    -- before we consult the SMT solver to check reachability.
    -- Only relevant if symExec is True
  , symExecMaxExplore :: Integer
    -- ^ Maximum number of states to explore before we stop exploring it.
    -- Only relevant if symExec is True
  , logicalCoverage :: Bool
    -- ^ Whether to collect logical coverage statistics
  , logicalCoverageTopN :: Int
    -- ^ Number of methods to show in logical coverage summaries
  , logicalCoverageMaxReasons :: Int
    -- ^ Maximum number of revert reasons stored per method
  , logicalCoverageMaxSamples :: Int
    -- ^ Maximum number of samples for future expansions
  , logicalCoverageMaxDepth :: Int
    -- ^ Maximum depth for nested types in future expansions
  , engine :: Engine
    -- ^ Which EVM runs the calls while fuzzing
  , engineCheck :: Int
    -- ^ With evm2: every how many sequences a worker runs one in hevm as
    -- well and compares. 0 for never.
  , cores :: [CoreKind]
    -- ^ The kinds of the fuzz workers, see 'coreOf'. Empty: all are 'Echidna'.
  , medusishRules :: Rules
    -- ^ What a 'Medusish' worker goes by, see 'switchesOff'
  , startsKept :: Int
    -- ^ How many states wait for workers of 'isDeep' kinds to begin at, the newest ones
  , fromSetUp :: Double
    -- ^ The share of the sequences of a deep worker that begin after setUp and continue what
    -- was found there, before anything else is chosen. States of the pool wear out: some
    -- functions fail there for good, because an earlier call broke what they need
  , smallSteps :: Bool
    -- ^ Whether workers without a core also change numbers by a little, see 'Echidna.ABI.mutateNum'
  , knownAddresses :: Bool
    -- ^ Whether medusish workers take addresses as 'Echidna.ABI.knownAddresses' says
  , fairCorpus :: Bool
    -- ^ Avoid starving early corpus entries and keep worker dictionaries bounded. How entries
    -- are chosen goes into 'feedback' when the config is read: a change here comes too late for that
  , activeContracts :: Bool
    -- ^ Prioritize contracts with recent storage writes, log-scale uints, and save pool state at find
  , contractInteractions :: Bool
    -- ^ What 'feedback' is where the config does not say it, see 'Echidna.Types.Feedback.feedbackFromLegacy'.
    -- It goes into 'feedback' when the config is read, and nothing asks for it after that: to
    -- change a rule later, change 'feedback'
  , sourceNumbers :: Maybe Bool
    -- ^ Whether numbers and strings of the sources go into the dictionary of the workers
    -- without a core. Nothing: with several kinds of workers, when Slither gave none
  , foundryCheckInterval :: Int
    -- ^ After how many calls a 'Foundry' worker asks the invariants, see 'Rules'
  , foundryInvariantReverts :: Bool
    -- ^ Whether an invariant that a 'Foundry' worker asks fails by any revert
  , foundryCallsViews :: Maybe Bool
    -- ^ Whether 'Foundry' workers call views. Nothing: when there are no 'Echidna' workers
  , callTestFunctions :: Bool
    -- ^ Whether the other kinds of workers call functions named like a test, see 'isEntryPoint'
  , foundryLiteralsFrom :: [FilePath]
    -- ^ More folders whose numbers and strings 'Foundry' workers use, see 'projectCode'
  , foundrySavedStates :: HowMany
    -- ^ How many of the 'Foundry' workers begin runs at states that earlier runs left
  , foundryDictionary :: DictionaryLimits
    -- ^ How much a 'Foundry' worker remembers
  , foundrySharesFinds :: Bool
    -- ^ Whether a 'Foundry' worker gets what the others keep after the start corpus
  , foundryKeepsTimeOfReverts :: Bool
    -- ^ Whether the time that a reverted call set stays for the next call of a 'Foundry' worker
  , foundryBatch :: Maybe Int
    -- ^ No key in the config: only for tests, in which all runs begin in Rust then. So
    -- many milliseconds a 'Foundry' worker plays there before it looks here again
  , foundryRuns :: FoundryRuns
    -- ^ Where the runs of 'Foundry' workers are played
  , stored :: !StoredConf
    -- ^ What is not a default yet of how 'isDeep' kinds use the numbers in the storage
  , feedback :: !FeedbackConf
    -- ^ What counts as new besides coverage, and what is made of it
  , explicitMutConsts :: !Bool
    -- ^ No key in the config: whether 'mutConsts' stands there. Then nothing changes them
  , shrinkTimeout :: !(Maybe Int)
    -- ^ How many seconds the shortening can take once no worker fuzzes any more, see
    -- 'Echidna.Shorten.waitUntilDoneFor'. Nothing: until 'shrinkLimit'
  , maxUnexpectedErrors :: !Int
    -- ^ So many errors that nobody expected within 'unexpectedErrorWindow' end the campaign, see
    -- 'Echidna.Errors.noteUnexpectedError'. Below 1: none do, they are only told and counted
  , unexpectedErrorWindow :: !Int
    -- ^ In seconds
  , deterministic      :: !Bool
    -- ^ Whether the same seed has to give the same campaign again: one worker, nothing beside
    -- it, and no rule that looks at a clock. The config reader sets what else follows from it
  }

-- | What the core of a foundry worker says about itself.
data CoreNumbers = CoreNumbers
  { runs        :: !Int
  , calls       :: !Int
    -- ^ that it was told of
  , sequences   :: !Int
    -- ^ in its corpus
  , favored     :: !Int
    -- ^ those of them that led to new coverage more often than others
  , jumps       :: !Int
    -- ^ that it has seen
  , inDictionary :: !Int
    -- ^ values, without the addresses
  , addresses   :: !Int
  , savedStates :: !Int
  , passedOn    :: !Int
    -- ^ finds that went to the other foundry workers
  , received    :: !Int
  , dropped     :: !Int
    -- ^ finds of others that came too fast
  , filesLeft   :: !Int
    -- ^ files of the start corpus that this core does not know yet
  , files       :: !Int
  , laterStarts :: !Int
    -- ^ runs that began at a saved state and not after setUp
  , usedStates  :: !Int
    -- ^ saved states that at least one run began at
  } deriving (Eq, Show)

-- | The state of a fuzzing campaign.
data WorkerState = WorkerState
  { workerId    :: !Int
    -- ^ Worker ID starting from 0
  , covSlot     :: !Int
    -- ^ Index of this agent's private coverage slot in 'Env.coverageSlots'
  , genDict     :: !GenDict
    -- ^ Generation dictionary
  , core        :: !CoreKind
    -- ^ The kind of this worker, which says whose corpus it uses. The symbolic
    -- worker counts as 'Echidna'.
  , rules       :: !Rules
    -- ^ How this worker chooses calls and what it keeps
  , coreNumbers :: !(Maybe CoreNumbers)
    -- ^ Of a foundry worker, after its last run
  , startFile   :: !(Maybe FilePath)
    -- ^ The file of the start corpus that is being replayed
  , diedOf      :: !(Maybe String)
    -- ^ The error that ended this worker
  , nowRunning  :: !(Maybe Text)
    -- ^ Who runs the sequence of now and where it is from, for messages about
    -- what it finds. Nothing when the config names no kinds of workers
  , beganAt     :: !(Maybe CoreKind)
    -- ^ Who left the state of 'starts' at which the sequence of now began. Nothing:
    -- it began after setUp, or at a state that only this worker has
  , usedStarts  :: !(Map CoreKind (Int, Int))
    -- ^ How many sequences began at states of each kind, and how many of these found
    -- new coverage
  , beginnings  :: !(Map Beginning Int)
    -- ^ How often each way to begin was taken, by a worker of a deep kind
  , storedValues :: !StoredPool
    -- ^ With a pool of states: what the calls of the sequence of now, and those before the
    -- state where it began, wrote to the storage, see 'Echidna.Types.Stored.noteStoredPool'
  , storedStats :: !(Maybe StoredStats)
    -- ^ What was done with these, if it is counted, see 'storedStatsEnabled' in the 'Env'
  , newCoverage :: !Bool
    -- ^ Flag to indicate new coverage found
  , ncallseqs   :: !Int
    -- ^ Number of times the callseq is called
  , ncalls      :: !Int
    -- ^ Number of calls executed while fuzzing
  , totalGas    :: !Int
    -- ^ Total gas consumed while fuzzing
  , runningThreads :: [ThreadId]
    -- ^ Extra threads currently being run,
    --   aside from the main worker thread
  , prioritizedSequences :: ![(Double, [(Text, [Maybe AbiValue])])]
    -- ^ Sequences of functions to prioritize during fuzzing
  , sampledFunctions :: !(Map Text SampleStats)
    -- ^ Functions whose calls are sampled for min/max return values and
    --   revert history. Keyed by canonical signature (e.g. "totalSupply()").
  , logicalCoverage :: !LogicalCoverage
    -- ^ Per-method call success, failure, and revert-reason stats
  }

initialWorkerState :: WorkerState
initialWorkerState =
  WorkerState { workerId = 0
              , covSlot = 0
              , genDict = emptyDict
              , core = Echidna
              , rules = rulesOf Echidna
              , coreNumbers = Nothing
              , diedOf = Nothing
              , startFile = Nothing
              , nowRunning = Nothing
              , beganAt = Nothing
              , usedStarts = Map.empty
              , beginnings = Map.empty
              , storedValues = emptyStoredPool
              , storedStats = Nothing
              , newCoverage = False
              , ncallseqs = 0
              , ncalls = 0
              , totalGas = 0
              , runningThreads = []
              , prioritizedSequences = []
              , sampledFunctions = Map.empty
              , logicalCoverage = emptyLogicalCoverage
              }

defaultTestLimit :: Int
defaultTestLimit = 50000

defaultSequenceLength :: Int
defaultSequenceLength = 100

defaultShrinkLimit :: Int
defaultShrinkLimit = 5000

defaultShrinkTimeout :: Maybe Int
defaultShrinkTimeout = Just 120

defaultMaxUnexpectedErrors :: Int
defaultMaxUnexpectedErrors = 50

defaultUnexpectedErrorWindow :: Int
defaultUnexpectedErrorWindow = 60

-- | For 'deterministic' campaigns, in place of the 900 seconds of the others
defaultDeterministicRefreshSeqs :: Int
defaultDeterministicRefreshSeqs = 2000

defaultSymExecTimeout :: Int
defaultSymExecTimeout = 30

defaultSymExecNWorkers :: Int
defaultSymExecNWorkers = 1

defaultSymExecMaxExplore :: Integer
defaultSymExecMaxExplore = 10

defaultSymExecMaxIters :: Integer
defaultSymExecMaxIters = 5

-- | Same default as in hevm, "everything else is unsound"
-- (https://github.com/argotorg/hevm/pull/252)
defaultSymExecAskSMTIters :: Integer
defaultSymExecAskSMTIters = 1

defaultLogicalCoverageTopN :: Int
defaultLogicalCoverageTopN = 10

defaultLogicalCoverageMaxReasons :: Int
defaultLogicalCoverageMaxReasons = 10

defaultLogicalCoverageMaxSamples :: Int
defaultLogicalCoverageMaxSamples = 20

defaultLogicalCoverageMaxDepth :: Int
defaultLogicalCoverageMaxDepth = 2

-- | Whether this worker makes calls with the values of its 'genDict'. The core
-- of a foundry worker has a dictionary of its own.
fillsDictionary :: WorkerState -> Bool
fillsDictionary worker = worker.core /= Foundry

-- | The rules of a fuzz worker.
rulesFor :: CampaignConf -> CoreKind -> Rules
rulesFor conf = \case
  Echidna -> rulesOf Echidna
  EchidnaDeep -> withStored $ rulesOf EchidnaDeep
  Medusish -> conf.medusishRules
  MedusishDeep -> withStored $ conf.medusishRules { pruneEvery = own.pruneEvery, storedShare = own.storedShare }
  Foundry -> (rulesOf Foundry) { invariants = Just conf.foundryCheckInterval }
  where
  own = rulesOf MedusishDeep
  -- the other kinds never get these, whatever the config says
  withStored rules = rules { storedInStructs = conf.stored.inStructs, storedByWriteKind = conf.stored.byWriteKind }

-- | What the feedback of the campaign means for a kind of worker. A running campaign has it ready,
-- see 'Echidna.Types.Config.strategyOf'
strategyFor
  :: CampaignConf
  -> Bool -- ^ Whether there is a pool of states
  -> CoreKind
  -> Strategy
strategyFor conf = resolveStrategy conf.feedback conf.fairCorpus conf.explicitMutConsts (fromInteger <$> [c1, c2, c3, c4])
  where (c1, c2, c3, c4) = conf.mutConsts

-- | The feedback of the campaign in one line, for its start, with the 'mutConsts' that the
-- workers use and where they come from, and whether the campaign is 'deterministic'
ppCampaignFeedback :: CampaignConf -> String
ppCampaignFeedback conf = ppFeedbackSummary conf.feedback <> "; mutConsts " <> show used <> " (" <> how <> ")"
  <> if conf.deterministic then "; deterministic" else ""
  where
  (c1, c2, c3, c4) = conf.mutConsts
  -- they are the same for all kinds, with and without a pool
  used = (strategyFor conf False Echidna).mutationConsts
  how | conf.explicitMutConsts = "explicit"
      | used /= map fromInteger [c1, c2, c3, c4] = "raised"
      | otherwise = "default"

-- | Get number of fuzzing workers (doesn't include sym exec worker)
-- Defaults to `N` if set to Nothing, where `N` is Haskell's -N value,
-- usually the number of cores, clamped between 1 and 4.
-- A 'deterministic' campaign has one, whatever else the config says.
getNFuzzWorkers :: CampaignConf -> Int
getNFuzzWorkers conf
  | conf.deterministic = 1
  | otherwise = maybe defaultN fromIntegral conf.workers
  where
    n = numCapabilities
    maxN = max 1 n
    defaultN = min 4 maxN -- capped at 4 by default
