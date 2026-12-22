{-# LANGUAGE GADTs #-}

-- | Replays that leave the campaign untouched. They run the campaign's own
-- 'execTxWithCov', but against an 'Env' whose coverage maps, counters and hit
-- counts are private and thrown away. The RPC session is shared: a replay may
-- add fetched values to its cache.
module Echidna.Minimize.Replay
  ( QueryKind(..)
  , FFIRefused(..)
  , Queries
  , newQueries
  , newQueriesWithFFI
  , readQueries
  , privateEnv
  , execPrivate
  , Outcome(..)
  , runTarget
  , compactVM
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (forM, unless, when)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (runStateT)
import Data.Bits (testBit)
import Data.IORef
import Data.Map qualified as Map
import Data.Primitive.PrimArray (readPrimArray)
import Data.Primitive.PrimVar (newPrimVar)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)

import EVM.Types hiding (Env)

import Echidna.Events (emptyEvents)
import Echidna.Exec (clearTxBookkeeping, execTxWithCovObserving, resetTxTransientState)
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Coverage (CovEntry(..), CoverageMap, edgeWords, newCovSlot)
import Echidna.Types.Coverage.PointId
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (Tx)

-- | What an execution asked the outside world for.
data QueryKind = FetchContract | FetchSlot | RunFFI | ReadEnv | GetCode
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The kinds of queries seen so far, and whether FFI commands may run.
data Queries = Queries { kinds :: IORef (Set QueryKind), ffi :: Bool }

-- | Executions stop with 'FFIRefused' before they would run a command. A
-- shorter sequence can reach one that the full sequence never ran.
newQueries :: IO Queries
newQueries = (`Queries` False) <$> newIORef mempty

newQueriesWithFFI :: IO Queries
newQueriesWithFFI = (`Queries` True) <$> newIORef mempty

readQueries :: Queries -> IO (Set QueryKind)
readQueries queries = readIORef queries.kinds

data FFIRefused = FFIRefused

instance Show FFIRefused where
  show _ = "the sequence runs FFI commands, whose effects are outside the VM"

instance Exception FFIRefused

-- | The same environment with fresh coverage state, no hit counts and no log
-- lines. Settings that affect execution are unchanged.
privateEnv :: Env -> IO Env
privateEnv env = do
  coverageRefInit <- newIORef mempty
  coverageRefRuntime <- newIORef mempty
  coveragePoints <- newPrimVar 0
  coverageEdgePoints <- newPrimVar 0
  hitCountUsed <- newPrimVar 0
  codehashMap <- newIORef =<< readIORef env.codehashMap
  pure env { cfg = env.cfg { solConf = env.cfg.solConf { quiet = True } }
           , coverageRefInit, coverageRefRuntime, coveragePoints, coverageEdgePoints
           , hitCountUsed, hitCountBudget = 0, codehashMap }

-- | Execute one transaction like the campaign does (see
-- 'Echidna.Execution.execTxOptC'). The first argument must be a 'privateEnv'.
execPrivate :: Env -> Queries -> VM Concrete -> Tx -> IO (VMResult Concrete, VM Concrete)
execPrivate env queries = execObserving env queries (const $ pure ())

-- | The extra argument sees the VM at the end of the execution, before
-- Echidna undoes a reverted transaction.
execObserving
  :: Env -> Queries -> (VM Concrete -> IO ()) -> VM Concrete -> Tx -> IO (VMResult Concrete, VM Concrete)
execObserving env queries atEnd vm tx = do
  slot <- newCovSlot 0
  ((r, _), vm') <- flip runReaderT env $
    runStateT (execTxWithCovObserving observe slot tx) (resetTxTransientState vm)
  pure (r, clearTxBookkeeping vm')
  where
  observe stopped = case stopped.result of
    Just (HandleEffect (Query q)) -> do
      let kind = case q of
            PleaseFetchContract {} -> FetchContract
            PleaseFetchSlot {} -> FetchSlot
            PleaseDoFFI {} -> RunFFI
            PleaseReadEnv {} -> ReadEnv
            PleaseGetCode {} -> GetCode
      when (kind == RunFFI && not queries.ffi) $ throwIO FFIRefused
      seen <- readIORef queries.kinds
      unless (kind `Set.member` seen) $ writeIORef queries.kinds $! Set.insert kind seen
    _ -> atEnd stopped

-- | Everything the target call does.
data Outcome = Outcome
  { result :: VMResult Concrete
  , logs :: [Expr Log]
    -- ^ Every log emitted, oldest first, including those of frames that
    -- reverted. Taken before Echidna undoes a reverted transaction, which
    -- drops them: the reason of a failed assertion is often only in a log.
  , after :: VM Concrete
  , coverage :: Set CoveragePointId
  , gasBurned :: Word64
  }

-- | Execute the target call and collect the coverage points it touches, on
-- its own: whether the campaign has already seen them does not matter.
runTarget :: Env -> Queries -> VM Concrete -> Tx -> IO Outcome
runTarget env queries vm tx = do
  env' <- privateEnv env
  emitted <- newIORef []
  (result, after) <- execObserving env' queries (writeIORef emitted . (.logs)) vm tx
  logs <- reverse <$> readIORef emitted
  coverage <- coveragePointIds =<< (<>) <$> entries env'.coverageRefInit <*> entries env'.coverageRefRuntime
  pure Outcome { result, logs, after, coverage, gasBurned = after.burned - vm.burned }
  where
  entries :: IORef CoverageMap -> IO [CovEntry]
  entries ref = Map.elems <$> readIORef ref

-- | All the bits set in the given entries.
coveragePointIds :: [CovEntry] -> IO (Set CoveragePointId)
coveragePointIds entries = fmap (Set.fromList . concat) $ forM entries $ \entry -> do
  let
    ids f arr n = fmap concat $ forM [0 .. n - 1] $ \w -> do
      bits <- readPrimArray arr w :: IO Int
      pure $ if bits == 0 then [] else [ f w b | b <- [0..63], bits `testBit` b ]
    point pcOrIx p = CoveragePointId { unitKind = entry.kind, unitKey = entry.key, slotIx = pcOrIx, point = p }
    bitPoint w b
      | even w = point (w `div` 2) (DepthPoint b)
      | otherwise = point (w `div` 2) (ResultPoint b)
  pcs <- ids bitPoint entry.bits (2 * entry.len)
  jumps <- maybe (pure []) (\bm -> ids (\w b -> point (64 * w + b) EdgePoint) bm edgeWords) entry.edges
  pure (pcs ++ jumps)

-- | Drop what the next transaction resets anyway (see
-- "Echidna.Minimize.State"), so that a VM can be kept cheaply.
compactVM :: VM Concrete -> VM Concrete
compactVM vm =
  vm { state = vm.state { stack = [], memory = SymbolicMemory mempty, returndata = mempty, calldata = mempty }
     , frames = []
     , traces = emptyEvents
     , logs = []
     , tx = vm.tx { txReversion = mempty }
     }
