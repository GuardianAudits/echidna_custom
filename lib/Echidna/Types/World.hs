module Echidna.Types.World where

import Data.Set (Set)

import EVM.Types (Addr, FunctionSelector)

import Echidna.Events (EventMap)
import Echidna.Types.Signature (SignatureMap, SolSignature)

-- | The world is composed by:
--    * A list of "human" addresses
--    * A high-priority map of signatures from every contract
--    * A low-priority map of signatures from every contract
--    * A list of function hashes from payable functions, which only Slither gives
--    * The same from the interfaces of the contracts, for 'MedusaValues'
--    * The functions in groups, for 'MedusaChoice'
data World = World
  { senders          :: Set Addr
  , highSignatureMap :: SignatureMap
  , lowSignatureMap  :: Maybe SignatureMap
  , payableSigs      :: [FunctionSelector]
  , payableInAbi     :: Set SolSignature
  , medusaFunctions  :: MedusaFunctions
  , assertSigs       :: [FunctionSelector]
  , eventMap         :: EventMap
  , invariants       :: Set SolSignature
    -- ^ What foundry workers ask after the calls and do not choose, see 'isInvariant'
  }
  deriving Show

-- | The functions as Medusa divides them, fuzzing/utils/fuzz_method_utils.go:51-81
-- and fuzzing/fuzzer_worker.go:244-282.
data MedusaFunctions = MedusaFunctions
  { changing   :: SignatureMap
  , views      :: SignatureMap
    -- ^ Also the pure ones
  , fallbacks  :: SignatureMap
  , properties :: Set SolSignature
    -- ^ In none of the maps: they are not chosen but asked after every call
  , leftOut    :: Set SolSignature
    -- ^ In none of the maps and never asked either, see 'Echidna.Types.Signature.isEntryPoint'
  }
  deriving Show
