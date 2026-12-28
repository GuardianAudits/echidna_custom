module Echidna.Types.SavedState where

import EVM.Types (VM, VMType(Concrete), W256)

import Echidna.Types.Core (CoreKind)
import Echidna.Types.Tx (Tx)

-- | A state that a sequence left, for later ones to begin at. It shares with the
-- state after setUp, and with the others, whatever did not change.
data SavedState = SavedState
  { state :: VM Concrete
  , calls :: [Tx]
    -- ^ The calls that lead there from the state after setUp, the last one first.
    -- States of the same sequence share them.
  , leftBy :: Maybe CoreKind
    -- ^ In the pool of all workers the kind of the one that left it. Nothing for a state
    -- that a foundry core keeps for itself
  , storedValues :: ![W256]
    -- ^ In the pool: values that the calls wrote to the storage, see 'WorkerState'
  }
