-- | One step into Rust for many runs of a foundry worker: what goes in and what
-- comes out. @evm2/src/cores/runs.rs@ has the order of the words and the reasons.
-- "Echidna.FoundryRuns" uses it.
module Echidna.FoundryBatch
  ( Limits(..)
  , Batch(..)
  , End(..)
  , GivenBack(..)
  , Why(..)
  , HowEnded(..)
  , Alone(..)
  , Sums(..)
  , setUpRuns
  , playBatch
  ) where

import Control.Monad (void)
import Control.Monad.State.Strict (lift)
import Data.ByteString (ByteString)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Word (Word64)

import EVM.FeeSchedule (FeeSchedule(..))
import EVM.Types (Addr, Block(..), FunctionSelector(..), VM(..), VMType(Concrete))

import Echidna.Evm2 (Change, blockWords, forgetState, getChange, getMissing, settle, startAgain)
import Echidna.Evm2.Foreign
import Echidna.Evm2.Words
import Echidna.Foundry (FoundryCore(..), fromCore, getCallAs)
import Echidna.LogicalCoverage (FunctionSum(..))
import Echidna.LogicalCoverage.Types (CallStats(..), ParamStats(..))
import Echidna.Signs (Signs, putSigns)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Evm2 (Evm2, Worker(..))
import Echidna.Types.Tx (Tx, TxConf(..))

-- | When Rust comes back.
data Limits = Limits
  { milliseconds :: Maybe Int
    -- ^ Also in the middle of a run, which goes on in the next batch
  , atMost       :: Maybe Int
    -- ^ No run begins after so many calls and runs. With 0 only the open one ends
  , untilHevm    :: Maybe Int
    -- ^ The run that ends as this one comes back, to run in hevm too
  , everyRun     :: Bool
    -- ^ Each one comes back, for a comparison
  }

data Batch = Batch
  { sums :: Sums
  , end  :: End
  }

data End
  = Pause Bool             -- ^ The limits are reached. Is a run open?
  | Missing (IO ())        -- ^ Do this, then go on
  | ComesBack GivenBack    -- ^ A run that is over
  | Refused Text GivenBack -- ^ evm2 cannot go on with it, and the run is not over

-- | A run that left nothing in Rust but what the core learned.
data GivenBack = GivenBack
  { why      :: [(Why, Int)]       -- ^ What there is to look at, and after which call
  , before   :: [Tx]               -- ^ The calls that lead to the saved state where it began
  , made     :: [(Tx, HowEnded)]   -- ^ Its own
  , waiting  :: Maybe (Tx, ByteString)
    -- ^ The call that evm2 refuses, with its calldata. The core waits to hear how it ends
  , compared :: Maybe Alone        -- ^ With 'everyRun'
  }

data Why = SomethingNew | Sign | Question | TurnOfHevm | EveryRun | Forgotten
  deriving (Eq, Ord, Show, Enum, Bounded)

data HowEnded = HowEnded
  { reverted :: Bool
  , gasUsed  :: Word64
  , output   :: ByteString
  } deriving (Eq, Show)

-- | What Rust makes of one run alone.
data Alone = Alone
  { sums    :: Sums
  , hits    :: [Word64]
    -- ^ As @evm2_machine_counts@ writes them
  , changes :: [Change]
    -- ^ What its calls changed, one after the other
  , oldNumbers :: Bool
    -- ^ After too many codes their numbers start again: 'hits' still has those from before
  }

-- | What runs did that ended in Rust.
data Sums = Sums
  { runs      :: Int
  , calls     :: Int
  , gas       :: Int
  , functions :: [FunctionSum]
  , others    :: [(Addr, ByteString, HowEnded)]
    -- ^ Calls of which Rust does not know that their calldata is the exact encoding
    -- of arguments. No gas is given for these.
  }

-- | Tell the core once what is the same for all runs. The 'VM' is that after setUp.
setUpRuns :: Env -> VM Concrete -> FoundryCore -> IO ()
setUpRuns env vm foundry = void $
  withWords input $ \p n -> fromCore foundry (c_coreSetup foundry.core p n) (const $ pure ())
  where
  conf = env.cfg.campaignConf
  fees = vm.block.schedule
  input = blockWords vm.block . (env.cfg.txConf.txGas :)
    . (fees.g_transaction :) . (fees.g_txdatazero :) . (fees.g_txdatanonzero :)
    . optional word (Just conf.foundryCheckInterval)
    -- the longest waits, if the time of a reverted call is kept
    . optional (\(time, blocks) -> num time . num blocks)
      (if conf.foundryKeepsTimeOfReverts then Just (env.cfg.txConf.maxTimeDelay, env.cfg.txConf.maxBlockDelay) else Nothing)

-- | Let the core play runs until one of the limits. 'Nothing' when it failed, now or
-- earlier. The hit counts of the runs are taken here, the rest is for the caller.
playBatch :: Env -> Evm2 -> FoundryCore -> Signs -> Limits -> IO (Maybe Batch)
playBatch env evm2 foundry signs limits = do
  -- whatever comes, the machine has another state then
  forgetState foundry.worker
  withWords input $ \p n -> fromCore foundry (c_coreRuns foundry.core foundry.worker.machine p n) getBatch
  where
  input = optional word limits.milliseconds . optional word limits.atMost . optional word limits.untilHevm
    . flag limits.everyRun . putSigns signs

  getBatch reason = do
    begin <- case reason of
      0 -> const . Pause . (== 1) <$> word64
      1 -> pure ComesBack
      4 -> Refused . decodeUtf8Lenient <$> getBytes
      _ -> const . Missing <$> getMissing env foundry.shared (reason - 1)
    sums <- getSums foundry
    todo <- word64
    lift $ settle evm2 foundry.worker todo
    end <- if reason `elem` [1, 4] then begin <$> getRun reason (startAgain todo) else pure $ begin nothing
    pure Batch { sums, end }

  nothing = GivenBack [] [] [] Nothing Nothing

  getRun reason oldNumbers = do
    why <- times $ (,) . toEnum <$> int <*> int
    before <- times $ fst <$> getCallAs foundry (pure False)
    made <- times $ (,) . fst <$> getCallAs foundry getFlag <*> getEnd
    waiting <- getOptional $ getCallAs foundry getFlag
    compared <- if limits.everyRun && reason == 1 then Just <$> getAlone oldNumbers else pure Nothing
    pure GivenBack { why, before, made, waiting, compared }

  getAlone oldNumbers = do
    sums <- getSums foundry
    hits <- times word64
    changes <- times getChange
    pure Alone { sums, hits, changes, oldNumbers }

getSums :: FoundryCore -> Reader Sums
getSums foundry = Sums <$> int <*> int <*> int <*> times getFunction <*> times getOther
  where
  getFunction = do
    target <- getAddress
    selector <- FunctionSelector . fromIntegral <$> word64
    totalCalls <- int
    successCalls <- int
    calldataLenMin <- Just <$> int
    calldataLenMax <- Just <$> int
    argStatsSuccess <- times getArgument
    argStatsFailure <- times getArgument
    reverts <- times $ getBytes <* word64 -- how often each came is in the order too
    order <- times int
    pure FunctionSum
      { target
      , signature = foundry.functions Map.! (target, selector)
      , stats = CallStats { totalCalls, successCalls, failedCalls = totalCalls - successCalls, calldataLenMin, calldataLenMax
                          , revertReasons = mempty, argStatsSuccess, argStatsFailure }
      , reverts, order }
  getArgument = word64 >>= \case
    1 -> getRange toInteger
    2 -> getRange $ \n -> if n < 2 ^ (255 :: Int) then toInteger n else toInteger n - 2 ^ (256 :: Int)
    3 -> ParamBool <$> int <*> int
    _ -> pure ParamUnsupported
  getRange toNumber = do
    count <- int
    minValue <- toNumber <$> getNum
    maxValue <- toNumber <$> getNum
    pure ParamNumeric { minValue, maxValue, count }
  getOther = do
    target <- getAddress
    calldata <- getBytes
    reverted <- getFlag
    output <- getBytes
    _revertsBefore <- word64
    pure (target, calldata, HowEnded { reverted, gasUsed = 0, output })

getEnd :: Reader HowEnded
getEnd = HowEnded <$> getFlag <*> word64 <*> getBytes
