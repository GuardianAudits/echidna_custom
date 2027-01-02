{-# LANGUAGE CPP #-}

-- | The functions of the Rust library in @evm2/@. A build without the cabal
-- flag @evm2@ has none of them, and no engine other than hevm.
module Echidna.Evm2.Foreign where

import Data.Word (Word64)
import Foreign (Ptr)
import Foreign.C.Types (CSize(..))

import Echidna.Types.Evm2 (Base, Core, Machine)

-- | Whether this build has the engine.
available :: Bool

#ifdef EVM2
available = True

foreign import ccall safe "evm2_wire_version" c_wireVersion :: IO Word64
foreign import ccall safe "evm2_base_new" c_baseNew :: Ptr Word64 -> CSize -> IO (Ptr Base)
foreign import ccall safe "evm2_learn_slot" c_learnSlot :: Ptr Base -> Ptr Word64 -> IO Word64
foreign import ccall safe "evm2_learn_account" c_learnAccount :: Ptr Base -> Ptr Word64 -> CSize -> IO Word64
foreign import ccall safe "evm2_machine_new" c_machineNew :: Ptr Base -> IO (Ptr Machine)
foreign import ccall safe "evm2_machine_free" c_machineFree :: Ptr Machine -> IO ()
foreign import ccall safe "evm2_machine_reset" c_machineReset :: Ptr Machine -> Ptr Word64 -> CSize -> IO Word64
foreign import ccall safe "evm2_machine_call" c_machineCall :: Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_machine_check" c_machineCheck :: Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_machine_count" c_machineCount :: Ptr Machine -> IO Word64
foreign import ccall safe "evm2_machine_counts" c_machineCounts :: Ptr Machine -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_precompile" c_precompile :: Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_machine_judge" c_machineJudge :: Ptr Machine -> Word64 -> IO Word64
foreign import ccall safe "evm2_machine_judge_alone" c_machineJudgeAlone :: Ptr Machine -> IO Word64
foreign import ccall safe "evm2_selftest" c_selftest :: IO Word64
foreign import ccall safe "evm2_allocator" c_allocator :: IO Word64
foreign import ccall unsafe "evm2_free" c_free :: Ptr Word64 -> CSize -> IO ()

-- the core of a foundry worker, evm2/src/cores.rs
foreign import ccall safe "evm2_core_new" c_coreNew :: Ptr Base -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_import" c_coreImport :: Ptr Core -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_begin" c_coreBegin :: Ptr Core -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_next" c_coreNext :: Ptr Core -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_call" c_coreCall :: Ptr Core -> Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_tell_plain" c_coreTellPlain :: Ptr Core -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_end" c_coreEnd :: Ptr Core -> Word64 -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_setup" c_coreSetup :: Ptr Core -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_runs" c_coreRuns :: Ptr Core -> Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_machine_same_code" c_sameCode :: Ptr Machine -> Word64 -> Word64 -> IO Word64
foreign import ccall safe "evm2_core_stats" c_coreStats :: Ptr Core -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_core_free" c_coreFree :: Ptr Core -> IO ()
#else
available = False

-- The configuration refuses every engine but hevm, so nothing calls these.
c_wireVersion :: IO Word64
c_wireVersion = notBuilt
c_baseNew :: Ptr Word64 -> CSize -> IO (Ptr Base)
c_baseNew = notBuilt
c_learnSlot :: Ptr Base -> Ptr Word64 -> IO Word64
c_learnSlot = notBuilt
c_learnAccount :: Ptr Base -> Ptr Word64 -> CSize -> IO Word64
c_learnAccount = notBuilt
c_machineNew :: Ptr Base -> IO (Ptr Machine)
c_machineNew = notBuilt
c_machineFree :: Ptr Machine -> IO ()
c_machineFree = notBuilt
c_machineReset :: Ptr Machine -> Ptr Word64 -> CSize -> IO Word64
c_machineReset = notBuilt
c_machineCall :: Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_machineCall = notBuilt
c_machineCheck :: Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_machineCheck = notBuilt
c_machineCount :: Ptr Machine -> IO Word64
c_machineCount = notBuilt
c_machineCounts :: Ptr Machine -> Ptr CSize -> IO (Ptr Word64)
c_machineCounts = notBuilt
c_precompile :: Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_precompile = notBuilt
c_machineJudge :: Ptr Machine -> Word64 -> IO Word64
c_machineJudge = notBuilt
c_machineJudgeAlone :: Ptr Machine -> IO Word64
c_machineJudgeAlone = notBuilt
-- No panic was caught, and the flag that asks for it works in every build.
c_selftest :: IO Word64
c_selftest = pure 0
c_allocator :: IO Word64
c_allocator = pure 0
c_free :: Ptr Word64 -> CSize -> IO ()
c_free = notBuilt
c_coreNew :: Ptr Base -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_coreNew = notBuilt
c_coreImport :: Ptr Core -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_coreImport = notBuilt
c_coreBegin :: Ptr Core -> Ptr CSize -> IO (Ptr Word64)
c_coreBegin = notBuilt
c_coreNext :: Ptr Core -> Ptr CSize -> IO (Ptr Word64)
c_coreNext = notBuilt
c_coreCall :: Ptr Core -> Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_coreCall = notBuilt
c_coreTellPlain :: Ptr Core -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_coreTellPlain = notBuilt
c_coreEnd :: Ptr Core -> Word64 -> Ptr CSize -> IO (Ptr Word64)
c_coreEnd = notBuilt
c_coreSetup :: Ptr Core -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_coreSetup = notBuilt
c_coreRuns :: Ptr Core -> Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_coreRuns = notBuilt
c_sameCode :: Ptr Machine -> Word64 -> Word64 -> IO Word64
c_sameCode = notBuilt
c_coreStats :: Ptr Core -> Ptr CSize -> IO (Ptr Word64)
c_coreStats = notBuilt
c_coreFree :: Ptr Core -> IO ()
c_coreFree = notBuilt

notBuilt :: a
notBuilt = error "this Echidna was built without the evm2 engine"
#endif
