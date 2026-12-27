module Echidna.Types.World where

import Data.Set (Set)

import EVM.Types (Addr, FunctionSelector)

import Echidna.Events (EventMap)
import Echidna.Types.Signature (SignatureMap, SolSignature)

-- | The world is composed by:
--    * A list of "human" addresses
--    * A high-priority map of signatures from every contract
--    * A low-priority map of signatures from every contract
--    * A list of function hashes from payable functions
data World = World
  { senders          :: Set Addr
  , highSignatureMap :: SignatureMap
  , lowSignatureMap  :: Maybe SignatureMap
  , payableSigs      :: [FunctionSelector]
  , assertSigs       :: [FunctionSelector]
  , eventMap         :: EventMap
  , invariants       :: Set SolSignature
    -- ^ What foundry workers ask after the calls and do not choose, see 'isInvariant'
  }
  deriving Show
