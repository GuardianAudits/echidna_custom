-- | Which coverage points this shard has reached, as identifiers that mean the
-- same on every host, and which of them one call reaches.
module Echidna.Cluster.Points
  ( newKnownPoints
  , missingPoints
  , markKnown
  , attributePoints
  , callCoverage
  , isolatedCall
  ) where

import Control.Concurrent.MVar (modifyMVar_, newMVar, readMVar)
import Control.Monad (foldM, forM, when)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.Reader (MonadIO, MonadReader, ask, liftIO, runReaderT)
import Control.Monad.State.Strict (runStateT)
import Data.Bits (clearBit, complement, countTrailingZeros, setBit, shiftL, shiftR, (.&.))
import Data.IORef (newIORef, readIORef)
import Data.Map.Strict qualified as Map
import Data.Primitive.PrimArray
  (getSizeofMutablePrimArray, newPrimArray, readPrimArray, setPrimArray, writePrimArray)
import Data.Primitive.PrimVar (newPrimVar)
import Data.Set (Set)
import Data.Set qualified as Set

import EVM.Types (VM, VMType(Concrete))

import Echidna.Exec (clearTxBookkeeping, execTxWithCovObserving, resetTxTransientState)
import Echidna.Minimize.Replay (compactVM, execFast, newQueriesWithFFI, privateEnv, runAlone)
import Echidna.Types.Cluster (Bitmap, Finding(..), KnownPoints(..))
import Echidna.Types.Config (Env(..))
import Echidna.Types.Coverage (CovEntry(..), CoverageMap, edgeWords, newCovSlot)
import Echidna.Types.Coverage.PointId
import Echidna.Types.Tx (Tx, TxResult(Stop))

-- | Everything covered so far (by the deployment) counts as known.
newKnownPoints :: Env -> IO KnownPoints
newKnownPoints env = do
  known <- KnownPoints <$> newMVar mempty
  covered <- missingPoints env known
  markKnown env known (Set.fromList covered)
  pure known

-- | The covered points that are not known. Reads every bitmap once.
missingPoints :: Env -> KnownPoints -> IO [CoveragePointId]
missingPoints env (KnownPoints var) = do
  known <- readMVar var
  entries <- (++) <$> readEntries env.coverageRefInit <*> readEntries env.coverageRefRuntime
  concat <$> forM entries (\e -> entryPoints (Map.lookup (e.kind, e.key) known) e)
  where readEntries ref = Map.elems <$> readIORef ref

-- | Points of units this shard never executed are ignored: they get their
-- bitmap when the unit shows up.
markKnown :: Env -> KnownPoints -> Set CoveragePointId -> IO ()
markKnown env (KnownPoints var) points = modifyMVar_ var $ \known -> do
  units <- (<>) <$> units' env.coverageRefInit <*> units' env.coverageRefRuntime
  foldM (mark units) known points
  where
  units' ref = Map.fromList . map (\e -> ((e.kind, e.key), e)) . Map.elems <$> (readIORef ref :: IO CoverageMap)
  mark units known p = case (Map.lookup unit known, Map.lookup unit units) of
    (Just maps, _) -> set maps >> pure known
    (Nothing, Just entry) -> do
      maps <- (,) <$> zeroed (2 * entry.len) <*> zeroed edgeWords
      set maps
      pure (Map.insert unit maps known)
    (Nothing, Nothing) -> pure known
    where
    unit = (p.unitKind, p.unitKey)
    set (bits, edges) = case p.point of
      DepthPoint b -> setIn bits (2 * p.slotIx) b
      ResultPoint b -> setIn bits (2 * p.slotIx + 1) b
      EdgePoint -> setIn edges (p.slotIx `shiftR` 6) (p.slotIx .&. 63)
  -- identifiers come from other hosts as well
  setIn bm ix b = do
    size <- getSizeofMutablePrimArray bm
    when (ix >= 0 && ix < size && b >= 0 && b < 64) $
      readPrimArray bm ix >>= writePrimArray bm ix . (`setBit` b)
  zeroed n = do
    bm <- newPrimArray n
    setPrimArray bm 0 n 0
    pure bm

-- | The points of a unit that are not in the given bitmaps.
entryPoints :: Maybe (Bitmap, Bitmap) -> CovEntry -> IO [CoveragePointId]
entryPoints known entry = do
  pcs <- scan entry.bits (fst <$> known) (2 * entry.len) $ \ix word ->
    let (pc, isResult) = (ix `shiftR` 1, odd ix)
    in if isResult
         -- The executor sets this one for every executed pc, next to the depth
         -- bit, so it says nothing of its own.
         then [ point pc (ResultPoint b) | b <- bitsOf (word `clearBit` fromEnum Stop) ]
         else [ point pc (DepthPoint b) | b <- bitsOf word ]
  edges <- case entry.edges of
    Nothing -> pure []
    Just bm -> scan bm (snd <$> known) edgeWords $ \ix word ->
      [ point ((ix `shiftL` 6) + b) EdgePoint | b <- bitsOf word ]
  pure (edges ++ pcs)
  where
  point slotIx p = CoveragePointId { unitKind = entry.kind, unitKey = entry.key, slotIx, point = p }
  bitsOf :: Int -> [Int]
  bitsOf 0 = []
  bitsOf w = let b = countTrailingZeros w in b : bitsOf (w `clearBit` b)
  scan :: Bitmap -> Maybe Bitmap -> Int -> (Int -> Int -> [CoveragePointId]) -> IO [CoveragePointId]
  scan live old size f = go (size - 1) []
    where
    go !ix acc
      | ix < 0 = pure acc
      | otherwise = do
          now <- readPrimArray live ix
          if now == 0 then go (ix - 1) acc else do
            before <- maybe (pure 0) (`readPrimArray` ix) old
            let new = now .&. complement before
            go (ix - 1) (if new == 0 then acc else f ix new ++ acc)

-- | The points of a finding that this shard has not dealt with yet, by the
-- index of the first call that reaches them. From then on they count as known.
-- Fuzzing found them in the campaign's engine and that says where they are; the
-- minimizer proves in hevm what is shared.
attributePoints :: Env -> KnownPoints -> VM Concrete -> Finding -> IO [(Int, [CoveragePointId])]
attributePoints env known vm0 finding = do
  queries <- newQueriesWithFFI
  private <- privateEnv env
  let
    ofCall index vm tx = do
      (alone, _, after) <- runAlone env.evm2 env queries (const (pure ())) vm tx
      points <- missingPoints alone known
      markKnown env known (Set.fromList points)
      pure ([ (index, points) | not (null points) ], after)
    -- without the states before the calls that gained: from the start
    replay _ [] = pure []
    replay vm ((index, tx) : rest)
      | null finding.gained || index `elem` finding.gained = do
          (found, after) <- ofCall index vm tx
          (found ++) <$> replay (compactVM after) rest
      | otherwise = do
          (_, after) <- execFast env.evm2 private queries vm tx
          replay (compactVM after) rest
    upToLast | null finding.gained = finding.txs
             | otherwise = take (maximum finding.gained + 1) finding.txs
  if null finding.before
    then replay vm0 (zip [0 ..] upToLast)
    else concat <$> sequence
      [ fst <$> ofCall index vm tx | (index, vm) <- zip finding.gained finding.before, tx <- take 1 (drop index finding.txs) ]

-- | Execute one call and return the complete set of points it reaches,
-- whatever was covered before: it runs against empty bitmaps. The shared
-- coverage of the campaign is not touched.
callCoverage
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => VM Concrete -> Tx -> m (Set CoveragePointId, VM Concrete)
callCoverage vm tx = do
  (env, vm') <- isolatedCall (const (pure ())) vm tx
  points <- liftIO $ do
    entries <- (++) <$> (Map.elems <$> readIORef env.coverageRefInit) <*> (Map.elems <$> readIORef env.coverageRefRuntime)
    sets <- forM entries (entryPoints Nothing)
    pure $! Set.fromList (concat sets)
  pure (points, vm')

-- | Execute one call, shown like in 'execTxWithCovObserving', and return an
-- environment that has the coverage of this call only.
isolatedCall
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => (VM Concrete -> IO ()) -> VM Concrete -> Tx -> m (Env, VM Concrete)
isolatedCall observe vm tx = do
  env <- ask
  slot <- liftIO $ newCovSlot 0
  coverageRefInit <- liftIO $ newIORef mempty
  coverageRefRuntime <- liftIO $ newIORef mempty
  coveragePoints <- liftIO $ newPrimVar 0
  coverageEdgePoints <- liftIO $ newPrimVar 0
  let emptyEnv = env { coverageRefInit, coverageRefRuntime, coveragePoints, coverageEdgePoints, hitCountBudget = 0, evm2 = Nothing }
  (_, vm') <- runReaderT (runStateT (execTxWithCovObserving observe slot tx) (resetTxTransientState vm)) emptyEnv
  pure (emptyEnv, clearTxBookkeeping vm')
