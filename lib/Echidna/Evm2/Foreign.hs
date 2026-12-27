{-# LANGUAGE CPP #-}

-- | The functions of the Rust library in @evm2/@. A build without the cabal
-- flag @evm2@ has none of them, and no engine other than hevm.
module Echidna.Evm2.Foreign where

import Data.Word (Word64)
import Foreign (Ptr)
import Foreign.C.Types (CSize(..))

import Echidna.Types.Evm2 (Base, Machine)

-- | Whether this build has the engine.
available :: Bool

#ifdef EVM2
available = True

foreign import ccall safe "evm2_base_new" c_baseNew :: Ptr Word64 -> CSize -> IO (Ptr Base)
foreign import ccall safe "evm2_learn_slot" c_learnSlot :: Ptr Base -> Ptr Word64 -> IO ()
foreign import ccall safe "evm2_learn_account" c_learnAccount :: Ptr Base -> Ptr Word64 -> CSize -> IO ()
foreign import ccall safe "evm2_machine_new" c_machineNew :: Ptr Base -> IO (Ptr Machine)
foreign import ccall safe "evm2_machine_reset" c_machineReset :: Ptr Machine -> Ptr Word64 -> CSize -> IO ()
foreign import ccall safe "evm2_machine_call" c_machineCall :: Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_machine_count" c_machineCount :: Ptr Machine -> IO ()
foreign import ccall safe "evm2_machine_counts" c_machineCounts :: Ptr Machine -> Ptr CSize -> IO (Ptr Word64)
foreign import ccall safe "evm2_machine_judge" c_machineJudge :: Ptr Machine -> Word64 -> IO ()
foreign import ccall safe "evm2_machine_judge_alone" c_machineJudgeAlone :: Ptr Machine -> IO ()
foreign import ccall unsafe "evm2_free" c_free :: Ptr Word64 -> CSize -> IO ()
#else
available = False

-- The configuration refuses every engine but hevm, so nothing calls these.
c_baseNew :: Ptr Word64 -> CSize -> IO (Ptr Base)
c_baseNew = notBuilt
c_learnSlot :: Ptr Base -> Ptr Word64 -> IO ()
c_learnSlot = notBuilt
c_learnAccount :: Ptr Base -> Ptr Word64 -> CSize -> IO ()
c_learnAccount = notBuilt
c_machineNew :: Ptr Base -> IO (Ptr Machine)
c_machineNew = notBuilt
c_machineReset :: Ptr Machine -> Ptr Word64 -> CSize -> IO ()
c_machineReset = notBuilt
c_machineCall :: Ptr Machine -> Ptr Word64 -> CSize -> Ptr CSize -> IO (Ptr Word64)
c_machineCall = notBuilt
c_machineCount :: Ptr Machine -> IO ()
c_machineCount = notBuilt
c_machineCounts :: Ptr Machine -> Ptr CSize -> IO (Ptr Word64)
c_machineCounts = notBuilt
c_machineJudge :: Ptr Machine -> Word64 -> IO ()
c_machineJudge = notBuilt
c_machineJudgeAlone :: Ptr Machine -> IO ()
c_machineJudgeAlone = notBuilt
c_free :: Ptr Word64 -> CSize -> IO ()
c_free = notBuilt

notBuilt :: a
notBuilt = error "this Echidna was built without the evm2 engine"
#endif
