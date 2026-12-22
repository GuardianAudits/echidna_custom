module Echidna.Types.Coverage.PointId where

import EVM.Solidity (CodeType)
import EVM.Types (W256)

-- | One coverage point, stable across hosts that run the same build.
data CoveragePointId = CoveragePointId
  { unitKind :: !CodeType  -- ^ runtime or creation code
  , unitKey  :: !W256      -- ^ compile-time codehash, 'CovEntry.key'
  , slotIx   :: !Int       -- ^ pc for depth and result points, bitmap index for edges
  , point    :: !PointKind
  } deriving (Eq, Ord, Show)

data PointKind
  = DepthPoint !Int   -- ^ bit in word 2*pc
  | ResultPoint !Int  -- ^ bit in word 2*pc+1
  | EdgePoint         -- ^ slotIx is the 16-bit edge hash
  deriving (Eq, Ord, Show)
