-- | State of the evm2 engine, see "Echidna.Evm2".
module Echidna.Types.Evm2 where

import Control.Concurrent.MVar (MVar)
import Data.IntMap.Strict (IntMap)
import Data.IORef (IORef)
import Data.Map.Strict (Map)
import Data.Vector (Vector)
import Foreign (Ptr)

import EVM.Types (Addr, Contract, EType(EAddr), Expr)

import Echidna.Types.Coverage (CovEntry)

data Base
data Machine

data Evm2 = Evm2
  { shared  :: MVar (Maybe Shared)
  , workers :: Vector (IORef (Maybe Worker))
  , replayer :: MVar (IORef (Maybe Worker))
    -- ^ For replays that need no coverage, one at a time
  , notes   :: IORef (Map String Int)
    -- ^ What was worth a line on stderr, and how often
  }

data Shared = Shared
  { base      :: Ptr Base
  , start     :: Map (Expr EAddr) Contract
    -- ^ The starting state, as 'base' has it
  , learned   :: IORef (Map Addr Contract)
    -- ^ Accounts of the live chain that calls asked for
  }

data Worker = Worker
  { machine :: Ptr Machine
  , holds   :: IORef (Map (Expr EAddr) Contract)
    -- ^ The contracts whose state the machine has now
  , units   :: IORef (IntMap (Maybe CovEntry))
    -- ^ Coverage of the codes, by the machine's numbers
  }
