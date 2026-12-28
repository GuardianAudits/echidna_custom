-- | What waits for hevm while foundry workers go on, see "Echidna.HevmQueue".
module Echidna.Types.HevmQueue where

import Control.Concurrent.STM (TVar, newTVarIO)
import Data.IORef (IORef, newIORef)
import Data.Map.Strict (Map)
import Data.Sequence (Seq)
import System.Random (StdGen)

import Echidna.Types.Test (EchidnaTest)
import Echidna.Types.Tx (Tx)

data HevmQueue = HevmQueue
  { waiting :: TVar (Seq (IO ()))
    -- ^ Sequences that hevm has to run
  , underWay :: TVar Int
    -- ^ How many threads are at one of these, or shorten a sequence
  , unsure :: TVar [Unsure]
    -- ^ The tests that failed in evm2 and of which hevm has not said yet whether
    -- it is so. They stay open until then
  , shortening :: IORef (Map Int Shortening)
    -- ^ How far the sequences of failed tests are, by the place in 'testRefs'
  }

data Unsure = Unsure
  { ref :: IORef EchidnaTest
  , txs :: [Tx]
  , second :: Maybe Second
  }

-- | Another sequence that fails a test while hevm has not run the first one. It
-- may come from a start file, which is replayed only once, so it must not be
-- lost if hevm refuses the first.
data Second = Second
  { txs :: [Tx]
  , run :: IO ()
  , forget :: IO ()
    -- ^ when the first was enough
  }

newHevmQueue :: IO HevmQueue
newHevmQueue = HevmQueue <$> newTVarIO mempty <*> newTVarIO 0 <*> newTVarIO [] <*> newIORef mempty

-- | A failing sequence that is being made shorter. evm2 says that it still fails.
data Shortening = Shortening
  { txs :: [Tx]
  , stage :: Stage
  , random :: StdGen
  }

-- | What is tried next. The last call always stays, it is the one that fails.
data Stage
  = Reverts
    -- ^ without the calls that revert
  | Groups Int Int
    -- ^ without so many calls, the last of them at this place. Their waits stay
  | Singles Int
    -- ^ without the call or wait at this place
  | AtRandom
    -- ^ what Echidna always did: drop one call, or make arguments smaller
  deriving (Eq, Show)
