-- | State of the evm2 engine, see "Echidna.Evm2".
module Echidna.Types.Evm2 where

import Control.Concurrent.MVar (MVar)
import Data.ByteString (ByteString)
import Data.IntMap.Strict (IntMap)
import Data.IORef (IORef)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Primitive.PrimVar (PrimVar)
import Data.Set (Set)
import Data.Vector (Vector)
import Foreign (Ptr)
import GHC.Exts (RealWorld)

import EVM.Solidity (CodeType)
import EVM.Types (Addr, Contract, EType(EAddr), Expr, W256)

import Echidna.Evm2.Words (WordBuf)
import Echidna.Types.Core (CoreKind)
import Echidna.Types.Coverage (CovEntry, CovSlot)

data Base
data Machine
-- | What chooses the calls of a foundry worker, see "Echidna.Foundry"
data Core

data Evm2 = Evm2
  { shared  :: MVar (Maybe Shared)
  , workers :: Vector (IORef (Maybe Worker))
  , replayer :: MVar (IORef (Maybe Worker))
    -- ^ For replays, one at a time
  , reports :: Reports
  , notes   :: IORef (Map String Int)
    -- ^ What was worth a line on stderr, and how often
  , disputed :: IORef (Set (String, [String]))
    -- ^ What hevm did not confirm in the running sequence, and what each engine
    -- says about it; each sequence has its own
  , printed :: IORef (Set Int)
    -- ^ Without a corpus folder: the sequences that the log has, by their hash
  }

-- | What a call says about its coverage
data Reports
  = NewCoverage -- ^ what is new to its machine, for fuzzing
  | NoCoverage
  | AllCoverage -- ^ all of its own
  | OnlyAnswer -- ^ nothing, and the call leaves no trace in its machine
  deriving Eq

data Shared = Shared
  { base      :: Ptr Base
  , start     :: Map (Expr EAddr) Contract
    -- ^ The starting state, as 'base' has it
  , learned   :: IORef (Map Addr Contract)
    -- ^ Accounts of the live chain that calls asked for
  , learnedSlots :: IORef (Map (Addr, W256) W256)
    -- ^ And slots. The contracts of a 'VM' do not have them until a call writes to them
  , coverageOf :: Map CoreKind KindCoverage
    -- ^ For the kinds that need one of their own, see 'Echidna.Evm2.judgeIn'
  }

data Worker = Worker
  { machine :: Ptr Machine
  , holds   :: IORef (Map (Expr EAddr) Contract)
    -- ^ The contracts whose state the machine has now
  , units   :: IORef (IntMap (Maybe (CovEntry, [(KindCoverage, CovEntry)])))
    -- ^ Coverage of the codes, by the machine's numbers: that of all workers,
    -- which the reports show, and those of 'ByCoverage'
  , codes   :: IORef (IntMap Contract)
    -- ^ The codes themselves, only for replays: each call has its own coverage
  , alone   :: IORef Bool
    -- ^ The last call reported 'AllCoverage', so 'units' belong to it only
  , counts  :: Maybe CovSlot
    -- ^ Where its hit counts go; without a slot the machine does not count
  , judge   :: Maybe Judge
    -- ^ When a call is new; without one, if it is new to the coverage of all
  , asked   :: IORef (Maybe (Ptr Core, ByteString))
    -- ^ Between the choice of a call and its end: the core that chose it and has
    -- to hear what it did, and the calldata. Always 'Nothing' for other calls and other workers.
  , advice  :: IORef Advice
    -- ^ What the core said about the state after the last call that it chose
  , touched :: IORef [Addr]
    -- ^ Accounts whose storage the last call modified. Nothing after a call that reverted or
    -- that hevm made
  , slotWrites :: IORef [(Addr, W256, W256, W256)]
    -- ^ The slots that are different after the last call: contract, slot, value before it,
    -- value after it. With the same exceptions
  , reqBuf  :: !WordBuf
    -- ^ Where the requests to the machine are written, one after the other. Owned by the single
    -- thread (or replayer MVar) that uses this worker; never shared concurrently
  }

-- | Which states a core wants to begin later runs at, by its own numbers.
data Advice = Advice
  { keepAs :: Maybe Int -- ^ Keep the state after this call
  , forget :: [Int]     -- ^ These are not needed any more
  }

noAdvice :: Advice
noAdvice = Advice Nothing []

-- | When a call is new for a worker that is not compared with all others.
data Judge
  = BySteps [KindCoverage]
    -- ^ a step is new, by Medusa's rule: the machine says it. These coverages only get
    -- the call too. They are for calls that hevm has to run, see 'Echidna.Evm2.judgedBy'
  | ByCoverage (NonEmpty KindCoverage)
    -- ^ something is new to the first of these, by Echidna's rule. The others only get it too

-- | What the workers of one kind have covered. That of the foundry workers has what
-- echidna workers covered as well, see 'Echidna.Evm2.judgeIn'. No report shows it.
data KindCoverage = KindCoverage
  { covered   :: IORef (Map (CodeType, W256) CovEntry)
  , edgeCount :: PrimVar RealWorld Int
    -- ^ 'recordEdge' wants a counter; nobody reads this one
  }
