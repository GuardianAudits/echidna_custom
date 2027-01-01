-- | The numbers that Haskell and the Rust library agree on, the same as in @evm2/src/ffi.rs@.
-- Nothing here needs the library, so every build has them.
module Echidna.Evm2.Protocol
  ( wireVersion
  -- * The first word of an answer
  , ansDone
  , ansMissingAccount
  , ansMissingSlot
  , ansRefused
  , ansReplaced
  , ansCoreFailed
  , ansDead
  , ansBusy
  -- * What a function returns that has no other answer
  , statusOk
  , statusFailed
  ) where

import Data.Word (Word64)

-- | The version of the format of all words that go over, see "Echidna.Evm2.Words". It is
-- @WIRE_VERSION@ there. Raise both with every change to the words of any function, and the one
-- in @tests/solidity/basic/evm2-wire-golden.txt@. The upper half of the 32 bits is a mark and
-- stays: so no version looks like a chain id or a count, as 1 would.
wireVersion :: Word64
wireVersion = 0xe200_0001

ansDone, ansMissingAccount, ansMissingSlot, ansRefused, ansReplaced, ansCoreFailed, ansDead, ansBusy :: Word64
-- It worked, and the result follows
ansDone = 0
-- An account of the live chain is missing: learn it and call again
ansMissingAccount = 1
-- A slot of the live chain is missing: the same
ansMissingSlot = 2
-- evm2 cannot do this call as hevm does, and a text says why
ansRefused = 3
-- evm2 panicked, and a new machine in the starting state took the place of the old one
ansReplaced = 4
-- The Foundry core failed, and a text says why
ansCoreFailed = 5
-- There is no machine, or it broke off and could not be replaced
ansDead = 6
-- Another thread uses the machine or the core now
ansBusy = 7

-- | 'ansReplaced', 'ansDead' and 'ansBusy' mean the same in a status.
statusOk, statusFailed :: Word64
statusOk = 0
statusFailed = 1
