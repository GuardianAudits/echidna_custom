-- | What waits for hevm while workers go on, see "Echidna.HevmQueue".
module Echidna.Types.HevmQueue where

import Control.Concurrent.QSem (QSem, newQSem)
import Control.Concurrent.STM (TVar, newTVarIO)
import Data.IORef (IORef, newIORef)
import Data.Map.Strict (Map)
import Data.Sequence (Seq)
import Data.Set (Set)
import Data.Word (Word64)
import System.Random (StdGen)

import Echidna.Types.Test (EchidnaTest)
import Echidna.Types.Tx (Tx)

data HevmQueue = HevmQueue
  { waiting :: TVar (Seq (IO ()))
    -- ^ Sequences that hevm has to run
  , underWay :: TVar Int
    -- ^ How many threads are at one of these, or shorten a sequence
  , confirming :: TVar Int
    -- ^ How many of them are at one of these. No deadline ends that
  , unsure :: TVar [Unsure]
    -- ^ The tests that failed in evm2 and of which hevm has not said yet whether
    -- it is so. They stay open until then
  , shortening :: IORef (Map Int Shortening)
    -- ^ How far the sequences of failed tests are, by the place in 'testRefs'
  , claimed :: TVar (Set Int)
    -- ^ The tests, by the same place, whose sequences a thread makes shorter right now.
    -- No other thread takes these
  , cutShort :: IORef (Set Int)
    -- ^ The tests whose sequences could still have got shorter at the deadline
  , shrinkSummary :: IORef (Maybe ShrinkSummary)
    -- ^ Nothing as long as the deadline has cut no sequence short
  , finished :: TVar (Set Int)
    -- ^ The fuzz workers that do not fuzz any more, or stay dead
  , campaignDeadline :: TVar (Maybe (Maybe Word64))
    -- ^ When the shortening ends, the same for all workers. Nothing until all of them are
    -- 'finished', and @Just Nothing@ when it has no end
  , hevmSlots :: QSem
    -- ^ So many threads can run a whole sequence in hevm at once. Each keeps all of its states
  , wake :: TVar Word64
    -- ^ Goes up with everything that can give a waiting thread something to do, or end its
    -- wait: the tests are no 'TVar's. Who finds nothing to do waits until this is another
    -- number than before it looked, see 'Echidna.HevmQueue.bumpWake'. Tests change only by
    -- 'Echidna.HevmQueue.modifyTestRef' and 'Echidna.HevmQueue.modifyTestRefs', which do that
  , tripwireMicros :: Int
    -- ^ After so many microseconds who waits looks again without 'wake', see 'fallbackTripwireMicros'
  , tripwires :: TVar Int
    -- ^ How often such a look found something that 'wake' had not told. Each time is a mistake
    -- in Echidna: something changed without 'Echidna.HevmQueue.bumpWake'
  , lastTripwireWake :: TVar (Maybe Word64)
    -- ^ The 'wake' value at which the tripwire last counted an unexpected error, so many waiting
    -- helpers do not spend the burst budget on one missed wake
  }

-- | Half a minute. Nothing should ever depend on it: without it a forgotten
-- 'Echidna.HevmQueue.bumpWake' could hold up the end of a campaign for good.
fallbackTripwireMicros :: Int
fallbackTripwireMicros = 30_000_000

-- | How many of the failed tests have a sequence with which the shortening was done.
data ShrinkSummary = ShrinkSummary
  { shortened :: !Int
  , total :: !Int
  , timedOut :: !Bool
    -- ^ The deadline came first
  } deriving (Eq, Show)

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
newHevmQueue = do
  waiting <- newTVarIO mempty
  underWay <- newTVarIO 0
  confirming <- newTVarIO 0
  unsure <- newTVarIO []
  shortening <- newIORef mempty
  claimed <- newTVarIO mempty
  cutShort <- newIORef mempty
  shrinkSummary <- newIORef Nothing
  finished <- newTVarIO mempty
  campaignDeadline <- newTVarIO Nothing
  hevmSlots <- newQSem 2
  wake <- newTVarIO 0
  tripwires <- newTVarIO 0
  lastTripwireWake <- newTVarIO Nothing
  pure HevmQueue
    { waiting, underWay, confirming, unsure, shortening, claimed, cutShort, shrinkSummary
    , finished, campaignDeadline, hevmSlots, wake, tripwireMicros = fallbackTripwireMicros, tripwires, lastTripwireWake }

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
