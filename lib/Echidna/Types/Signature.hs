{-# LANGUAGE GADTs #-}

module Echidna.Types.Signature where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.List.NonEmpty (NonEmpty)
import Data.Map (Map)
import Data.Text (Text)
import Data.Text qualified as T

import EVM.ABI (AbiType, AbiValue)
import EVM.Types (Addr, W256)

-- | Name of the contract
type ContractName = Text

-- | Name of a function
type FunctionName = Text

-- | Represents the type of a Solidity function.
-- A tuple for the name of the function and the 'AbiType's of any arguments it expects.
type SolSignature = (FunctionName, [AbiType])

-- | Represents a call to a Solidity function.
-- A tuple for the name of the function and then any 'AbiValue' arguments passed (as a list).
type SolCall = (FunctionName, [AbiValue])

-- | A contract is just an address with an ABI (for our purposes).
type ContractA = (Addr, NonEmpty SolSignature)

-- | Indexed by contracts' compile-time codehash; see `CodehashMap`.
type SignatureMap = Map W256 (NonEmpty SolSignature)

knownBzzrPrefixes :: [ByteString]
knownBzzrPrefixes =
  -- a1 65 "bzzr0" 0x58 0x20 (solc <= 0.5.8)
  [ BS.pack [0xa1, 0x65, 98, 122, 122, 114, 48, 0x58, 0x20]
  -- a2 65 "bzzr0" 0x58 0x20 (solc >= 0.5.9)
  , BS.pack [0xa2, 0x65, 98, 122, 122, 114, 48, 0x58, 0x20]
  -- a2 65 "bzzr1" 0x58 0x20 (solc >= 0.5.11)
  , BS.pack [0xa2, 0x65, 98, 122, 122, 114, 49, 0x58, 0x20]
  -- a2 64 "ipfs" 0x58 0x22 (solc >= 0.6.0)
  , BS.pack [0xa2, 0x64, 0x69, 0x70, 0x66, 0x73, 0x58, 0x22]
  ]

-- | A function that a foundry worker does not choose as a call. It asks it after
-- the calls, to see if it fails. In a test contract of Foundry these are the
-- names that Foundry takes. In others only @invariant_@ says so for sure: a suite
-- can have a handler @invariantWithdrawAll@, and there Foundry calls it as one.
isInvariant :: Bool -> SolSignature -> Bool
isInvariant foundryTest (name, inputs) = null inputs && any (`T.isPrefixOf` name) prefixes
  where prefixes = "invariant_" : if foundryTest then ["invariant", "statefulFuzz"] else []

-- | Whether a generator of calls may choose this function by itself. The entry
-- points of a suite are its handlers, whatever their names. Not among them are
-- setUp, what the test contract of forge-std has and, without
-- 'callTestFunctions', what is named like a test of Foundry. Echidna workers do
-- not ask this: they call everything.
isEntryPoint :: Bool -> SolSignature -> Bool
isEntryPoint callTests (name, inputs) = not $
  lower `elem` ["beforetestsetup", "afterinvariant"] || (lower == "setup" && null inputs)
  || (null inputs && name `elem` forgeStd)
  || not callTests && any (`T.isPrefixOf` name) ["test", "table"]
  where
  lower = T.toLower name
  forgeStd =
    [ "IS_TEST", "failed", "excludeArtifacts", "excludeContracts", "excludeSelectors", "excludeSenders", "targetArtifacts"
    , "targetArtifactSelectors", "targetContracts", "targetInterfaces", "targetSelectors", "targetSenders" ]
