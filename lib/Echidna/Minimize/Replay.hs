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
  , execFast
  , execFastObserving
  , Outcome(..)
  , runAlone
  , runTarget
  , TouchedPoints(..)
  , covers
  , coveragePointSet
  , countPoints
  , coverageBytes
  , compactVM
  ) where

import Control.Exception (Exception, throwIO)
import Control.Monad (filterM, forM, unless, when)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (runStateT)
import Data.Bits (popCount, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.Map qualified as Map
import Data.Primitive.PrimArray
  (PrimArray, foldlPrimArray', foldrPrimArray, getSizeofMutablePrimArray, indexPrimArray, readPrimArray, sizeofPrimArray, unsafeFreezePrimArray)
import Data.Primitive.PrimVar (newPrimVar)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Word (Word64)

import EVM.Solidity (CodeType)
import EVM.Types hiding (Env)

import Echidna.Events (emptyEvents)
import Echidna.Evm2 (Evm2, replayEvm2, withReplayer)
import Echidna.Exec (clearTxBookkeeping, execTxWithCovObserving, resetTxTransientState)
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Coverage (CovEntry(..), CoverageMap, newCovSlot)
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
           , hitCountUsed, hitCountBudget = 0, codehashMap, evm2 = Nothing }

-- | Execute one transaction like the campaign does (see
-- 'Echidna.Execution.execTxOptC'). The first argument must be a 'privateEnv'.
execPrivate :: Env -> Queries -> VM Concrete -> Tx -> IO (VMResult Concrete, VM Concrete)
execPrivate env queries = execObserving env queries (const $ pure ())

-- | 'execPrivate' in the campaign's fast engine, if there is one, and in hevm
-- if that refuses the call. No coverage comes from it, and nothing it says is a
-- proof: use it to get to a state from which hevm runs the call that matters.
execFast :: Maybe Evm2 -> Env -> Queries -> VM Concrete -> Tx -> IO (VMResult Concrete, VM Concrete)
execFast engine env queries = execFastObserving engine env queries (const $ pure ())

-- | The extra argument sees the VM as in 'execObserving'.
execFastObserving :: Maybe Evm2 -> Env -> Queries -> (VM Concrete -> IO ()) -> VM Concrete -> Tx -> IO (VMResult Concrete, VM Concrete)
execFastObserving engine env queries atEnd vm tx =
  maybe (pure Nothing) (\evm2 -> replayEvm2 env evm2 (resetTxTransientState vm) tx) engine >>= \case
    Nothing -> execObserving env queries atEnd vm tx
    Just (end, outcome) -> clearTxBookkeeping <$> outcome <$ atEnd end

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
  , coverage :: TouchedPoints
  , gasBurned :: Word64
  }

-- | Execute a call on its own: the environment returned has the coverage of
-- this call only, whether or not the campaign has already seen it. It runs in
-- the fast engine if there is one; that is not a proof.
runAlone
  :: Maybe Evm2 -> Env -> Queries -> (VM Concrete -> IO ()) -> VM Concrete -> Tx
  -> IO (Env, VMResult Concrete, VM Concrete)
runAlone engine env queries atEnd vm tx = do
  alone <- privateEnv env
  let run evm2 = execObserving alone { evm2 } queries atEnd vm tx
  (result, after) <- maybe (run Nothing) (`withReplayer` (run . Just)) engine
  pure (alone, result, after)

-- | Execute the target call and collect the coverage points it touches.
runTarget :: Maybe Evm2 -> Env -> Queries -> VM Concrete -> Tx -> IO Outcome
runTarget engine env queries vm tx = do
  emitted <- newIORef []
  (alone, result, after) <- runAlone engine env queries (writeIORef emitted . (.logs)) vm tx
  logs <- reverse <$> readIORef emitted
  coverage <- takeCoverage alone
  pure Outcome { result, logs, after, coverage, gasBurned = after.burned - vm.burned }

-- | The points an execution covered, as the bitmaps it left: words of depth and
-- result bits, and of edges, for each unit. A call of a large suite covers tens
-- of thousands of points, and a background replay that builds a set of them for
-- every call allocates so much that the garbage collector stops the fuzz workers.
newtype TouchedPoints = TouchedPoints (Map.Map (CodeType, W256) (PrimArray Int, PrimArray Int))
  deriving (Eq, Show)

-- | Whether the execution covered the point.
covers :: TouchedPoints -> CoveragePointId -> Bool
covers (TouchedPoints units) p = case Map.lookup (p.unitKind, p.unitKey) units of
  Nothing -> False
  Just (bits, edges) -> case p.point of
    DepthPoint b -> isSet bits (2 * p.slotIx) b
    ResultPoint b -> isSet bits (2 * p.slotIx + 1) b
    EdgePoint -> isSet edges (p.slotIx `div` 64) (p.slotIx `mod` 64)
  where isSet words' w b = w >= 0 && w < sizeofPrimArray words' && b >= 0 && b < 64 && testBit (indexPrimArray words' w) b

-- | Take the bitmaps out of a private environment that nothing uses any more.
takeCoverage :: Env -> IO TouchedPoints
takeCoverage env = do
  entries <- (<>) <$> readEntries env.coverageRefInit <*> readEntries env.coverageRefRuntime
  units <- forM entries $ \entry -> do
    bits <- unsafeFreezePrimArray entry.bits
    edges <- maybe (pure mempty) unsafeFreezePrimArray entry.edges
    pure ((entry.kind, entry.key), (bits, edges))
  pure $ TouchedPoints $ Map.fromList [ u | u@(_, (bits, edges)) <- units, anySet bits || anySet edges ]
  where
  readEntries :: IORef CoverageMap -> IO [CovEntry]
  readEntries ref = Map.elems <$> readIORef ref
  -- the same points have to mean the same value
  anySet = foldrPrimArray (\word rest -> word /= 0 || rest) False

-- | How many points there are.
countPoints :: TouchedPoints -> Int
countPoints (TouchedPoints units) = sum [ count bits + count edges | (bits, edges) <- Map.elems units ]
  where count = foldlPrimArray' (\n word -> n + popCount word) 0

-- | The same points give the same bytes on every host, and different points
-- different ones: for each unit its kind and hash, then its depth and result
-- bits and its edges, each as the number of words with a bit set and those
-- words with their positions.
coverageBytes :: TouchedPoints -> ByteString
coverageBytes (TouchedPoints units) = LBS.toStrict $ B.toLazyByteString $ foldMap unit (Map.toAscList units)
  where
  unit ((kind, key), (bits, edges)) =
    text (BS8.pack (show kind)) <> text (word256Bytes key) <> wordsOf bits <> wordsOf edges
  text t = B.word64BE (fromIntegral (BS.length t)) <> B.byteString t
  wordsOf arr =
    let used = [ (w, word) | w <- [0 .. sizeofPrimArray arr - 1], let word = indexPrimArray arr w, word /= 0 ]
    in B.word64BE (fromIntegral (length used))
       <> foldMap (\(w, word) -> B.word64BE (fromIntegral w) <> B.word64BE (fromIntegral word)) used

-- | All the points, which is expensive.
coveragePointSet :: TouchedPoints -> Set CoveragePointId
coveragePointSet (TouchedPoints units) = Set.fromList $ concatMap points (Map.toList units)
  where
  points ((unitKind, unitKey), (bits, edges)) =
    [ CoveragePointId { unitKind, unitKey, slotIx = w `div` 2, point = if even w then DepthPoint b else ResultPoint b }
    | (w, b) <- bitsOf bits ]
    ++ [ CoveragePointId { unitKind, unitKey, slotIx = 64 * w + b, point = EdgePoint } | (w, b) <- bitsOf edges ]
  bitsOf arr = go 0
    where
    go !w | w >= sizeofPrimArray arr = []
          | word == 0 = go (w + 1)
          | otherwise = [ (w, b) | b <- [0 .. 63], word `testBit` b ] ++ go (w + 1)
      where word = indexPrimArray arr w

-- | Drop what the next transaction resets anyway (see
-- "Echidna.Minimize.State"), so that a VM can be kept cheaply. The fields of a
-- VM are lazy: the changed ones are evaluated here, or they would keep the old
-- stack and memory, and those that a call changes, or they would keep the 'VM' before it.
compactVM :: VM Concrete -> VM Concrete
compactVM vm = state `seq` tx `seq` vm.env `seq` vm.block `seq` vm.result `seq`
  vm { state
     , frames = []
     , traces = emptyEvents
     , logs = []
     , tx
     }
  where
  state = vm.state { stack = [], memory = SymbolicMemory mempty, returndata = mempty, calldata = mempty }
  tx = vm.tx { txReversion = mempty }
