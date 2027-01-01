-- | What workers of deep kinds do with the numbers that calls wrote to the storage.
module Echidna.Types.Stored where

import Control.DeepSeq (force)
import Control.Monad.Random.Strict (MonadRandom, getRandom, getRandomR)
import Data.Aeson (FromJSON(..), withObject, (.:?), (.!=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC.Generics (Generic)

import EVM (cheatCode)
import EVM.Types (Addr, Expr(LitAddr), W256)

import Echidna.Types.Tx ()

-- | Rules that are off until an A/B run has measured them. The key @stored@ of the config,
-- see 'Echidna.Types.Campaign.rulesFor' for who goes by them.
data StoredConf = StoredConf
  { inStructs   :: !Bool
    -- ^ Whether a remembered number also goes into fields of structs and into dynamic arrays
  , byWriteKind :: !Bool
    -- ^ Whether a number that was overwritten in place counts for more than a new entry
  } deriving (Eq, Show, Generic)

defaultStoredConf :: StoredConf
defaultStoredConf = StoredConf { inStructs = False, byWriteKind = False }

instance FromJSON StoredConf where
  parseJSON = withObject "stored" $ \o ->
    -- a name with a mistake in it would else be a run without the rule
    case filter (`notElem` ["inStructs", "byWriteKind"]) (KeyMap.keys o) of
      unknown : _ -> fail $ "stored: unknown key " <> Key.toString unknown <> ", known are inStructs, byWriteKind"
      [] -> StoredConf
        <$> o .:? "inStructs" .!= defaultStoredConf.inStructs
        <*> o .:? "byWriteKind" .!= defaultStoredConf.byWriteKind

-- * The remembered values

-- | The values that the calls of a sequence wrote to the storage, never zero and each only
-- once in both lists together. The newest first.
data StoredPool = StoredPool
  { updated :: ![W256]
    -- ^ Those that took the place of another one. Without 'byWriteKind' all values are here
  , fresh   :: ![W256]
    -- ^ Those of slots that were zero before: entries of lists that only grow, new keys,
    -- first uses. Without 'byWriteKind' there are none
  } deriving (Eq, Show)

emptyStoredPool :: StoredPool
emptyStoredPool = StoredPool { updated = [], fresh = [] }

isEmptyPool :: StoredPool -> Bool
isEmptyPool pool = null pool.updated && null pool.fresh

-- | Add what a call wrote, for each slot its value before and after. At most so many values
-- are kept, and each one has the place of its last write.
--
-- By the kind of write (the flag) four fifths of the places are for values that were
-- overwritten and one fifth for new entries. What one of them does not use the other gets.
noteStoredPool :: Bool -> Int -> [(W256, W256)] -> StoredPool -> StoredPool
noteStoredPool byWriteKind cap writes pool
  | null wrote = pool
  | not byWriteKind =
      -- Legacy v5.0 cuts at cap before deduplicating within one call
      let new = distinct (take cap (snd <$> wrote))
      in StoredPool { updated = force $ take cap $ new <> (pool.updated `without` new), fresh = [] }
  | otherwise =
      let newUpdated = distinct [ new | (old, new) <- wrote, old /= 0 ]
          newFresh = distinct [ new | (old, new) <- wrote, old == 0 ]
          allUpdated = newUpdated <> (pool.updated `without` newUpdated)
          allFresh = newFresh <> (pool.fresh `without` newFresh)
          uGuar = (cap * 4) `div` 5
          uTake = take cap allUpdated
          -- exclude values guaranteed to stay in 'updated' before computing elastic room
          freshUnique = allFresh `without` take uGuar uTake
          !updated = force $ take (max uGuar (cap - length freshUnique)) uTake
          -- compared only with what stays there: a value that is cut there can stay here
          !fresh = force $ take (cap - length updated) $ allFresh `without` updated
      in StoredPool { updated, fresh }
  where
  wrote = filter ((/= 0) . snd) writes
  distinct = go 0 Set.empty
    where
    go _ _ [] = []
    go n seen (x : xs)
      | n >= cap = []
      | x `Set.member` seen = go n seen xs
      | otherwise = x : go (n + 1) (Set.insert x seen) xs
  values `without` others = let known = Set.fromList others in filter (`Set.notMember` known) values

-- | A value of the pool, and whether it is one of 'updated'.
--
-- When there are values of both sorts, one that was overwritten counts for four new
-- entries. With a fixed share for each sort a single one would be most of what is drawn.
drawStoredValue :: MonadRandom m => StoredPool -> m (Maybe (W256, Bool))
drawStoredValue = drawStoredValueWith False

-- | The same. With the flag two in ten are the sum or the difference of two values of one sort.
drawStoredValueWith :: MonadRandom m => Bool -> StoredPool -> m (Maybe (W256, Bool))
drawStoredValueWith combine pool
  | isEmptyPool pool = pure Nothing
  | null pool.fresh = Just <$> ofUpdated
  | null pool.updated = Just <$> ofFresh
  | otherwise = do
      let weight = 4 * length pool.updated
      place <- getRandomR (0, weight + length pool.fresh - 1)
      Just <$> if place < weight then ofUpdated else ofFresh
  where
  ofUpdated = (, True) <$> among pool.updated
  ofFresh = (, False) <$> among pool.fresh
  -- half of them from the newest ones
  among values = do
    let n = length values
    size <- if n > maxRecentStored then (\recent -> if recent then maxRecentStored else n) <$> getRandom else pure n
    let one = (values !!) <$> getRandomR (0, size - 1)
    a <- one
    if combine && size >= 2
      then getRandomR (0 :: Int, 9) >>= \case
        0 -> do
          b <- one
          let total = toInteger a + toInteger b
          pure $ if total < 2 ^ (256 :: Int) then fromInteger total else a
        1 -> do
          b <- one
          pure $ if a >= b then a - b else b - a
        _ -> pure a
      else pure a

-- | So many values are remembered. The chance to pick the right one falls with their
-- number, and an early one is lost when there are too few.
maxStored :: Int
maxStored = 200

maxRecentStored :: Int
maxRecentStored = 50

-- * New lowest and highest values of slots

-- | For each slot its lowest and highest 'bitBucket' and how often one of them was new, and
-- how often that was so for all slots together.
type CoreSlotExtrema = (Map (Addr, W256) (Int, Int, Int), Int)

noSlotExtrema :: CoreSlotExtrema
noSlotExtrema = (Map.empty, 0)

-- | Note the writes of a call: contract, slot, value before, value after. The result says
-- whether one of them took a slot to an order of magnitude that it never had.
--
-- The numbers are limits: of slots, of hits for each slot, and of hits for all of them. With
-- the last one reached nothing changes any more. A slot that came in stays.
--
-- Every slot comes in with its first write, as long as there is room. By the kind of write
-- (the flag) only one that is overwritten does, with both values. So the entries of lists
-- that only grow do not fill the places.
stepSlotExtrema :: Bool -> Int -> Int -> Int -> CoreSlotExtrema -> [(Addr, W256, W256, W256)] -> (CoreSlotExtrema, Bool)
stepSlotExtrema byWriteKind maxSlots maxPerSlot maxTotal before@(slotsBefore, totalBefore) writes
  | totalBefore >= maxTotal = (before, False)
  | otherwise = case foldl' step (slotsBefore, totalBefore, False) writes of
      (!slots, !total, !found) -> ((slots, total), found)
  where
  step unchanged@(!slots, !total, !found) (addr, slot, old, new)
    | LitAddr addr == cheatCode = unchanged
    | otherwise = case Map.lookup (addr, slot) slots of
        Just (low, high, count)
          | total < maxTotal && count < maxPerSlot && (bucket < low || bucket > high) ->
              (insert (min low bucket) (max high bucket) (count + 1), total + 1, True)
          | otherwise -> unchanged
        Nothing
          | Map.size slots >= maxSlots -> unchanged
          | not byWriteKind -> (insert bucket bucket 0, total, found)
          | old /= 0 && new /= 0 -> (insert (min bucketBefore bucket) (max bucketBefore bucket) 0, total, found)
          | otherwise -> unchanged
    where
    bucket = bitBucket new
    bucketBefore = bitBucket old
    insert !low !high !count = Map.insert (addr, slot) (low, high, count) slots

-- | The order of magnitude of a value: 0 for zero, else how many bits it has, 1 to 256.
bitBucket :: W256 -> Int
bitBucket 0 = 0
bitBucket w = go (toInteger w) 0 128
  where
    go x acc 0 = acc + if x > 0 then 1 else 0
    go x acc step =
      let shifted = x `div` (2 ^ step)
      in if shifted > 0 then go shifted (acc + step) (step `div` 2) else go x acc (step `div` 2)

maxTrackedSlotsPerCore :: Int
maxTrackedSlotsPerCore = 512

maxExtremaPerSlot :: Int
maxExtremaPerSlot = 48

maxExtremaPerCore :: Int
maxExtremaPerCore = 384

-- * Counters

-- | What a worker did with stored numbers, to measure the rules above. Only counted with
-- @ECHIDNA_STORED_STATS=1@ in the environment.
data StoredStats = StoredStats
  { writesNew         :: !Int -- ^ writes to a slot that was zero
  , writesUpdate      :: !Int -- ^ writes that took the place of another value
  , writesClear       :: !Int -- ^ writes of zero
  , drawsEmpty        :: !Int
    -- ^ New calls that came when nothing was remembered. No dice are thrown then, so these
    -- are all such calls, and the draws only the share 'storedShare' of the others
  , drawsFull         :: !Int -- ^ draws from a pool that was full
  , drawsUpdated      :: !Int -- ^ draws of a value of 'updated'. Without 'byWriteKind' all
  , drawsFresh        :: !Int -- ^ draws of a value of 'fresh'
  , drawsMissedFit    :: !Int -- ^ draws of a value that no argument had room for
  , drawsInjected     :: !Int -- ^ draws of a value that an argument got
  , extremaBudgetHits :: !Int
    -- ^ Calls that wrote when the kind of the worker had no 'maxExtremaPerCore' left
  } deriving (Eq, Show)

instance Semigroup StoredStats where
  a <> b = StoredStats
    { writesNew = a.writesNew + b.writesNew
    , writesUpdate = a.writesUpdate + b.writesUpdate
    , writesClear = a.writesClear + b.writesClear
    , drawsEmpty = a.drawsEmpty + b.drawsEmpty
    , drawsFull = a.drawsFull + b.drawsFull
    , drawsUpdated = a.drawsUpdated + b.drawsUpdated
    , drawsFresh = a.drawsFresh + b.drawsFresh
    , drawsMissedFit = a.drawsMissedFit + b.drawsMissedFit
    , drawsInjected = a.drawsInjected + b.drawsInjected
    , extremaBudgetHits = a.extremaBudgetHits + b.extremaBudgetHits
    }

instance Monoid StoredStats where
  mempty = StoredStats 0 0 0 0 0 0 0 0 0 0

-- | Count the writes of a call, without those of cheatcodes.
countWrites :: [(Addr, W256, W256, W256)] -> StoredStats -> StoredStats
countWrites writes before = foldl' count before writes
  where
  count stats (addr, _, old, new)
    | LitAddr addr == cheatCode = stats
    | new == 0 = stats { writesClear = stats.writesClear + 1 }
    | old == 0 = stats { writesNew = stats.writesNew + 1 }
    | otherwise = stats { writesUpdate = stats.writesUpdate + 1 }

-- | Count a draw from this pool: whether the value was one of 'updated', and whether an
-- argument got it.
countDraw :: StoredPool -> Bool -> Bool -> StoredStats -> StoredStats
countDraw pool wasUpdated injected stats = stats
  { drawsFull = stats.drawsFull + one (length pool.updated + length pool.fresh >= maxStored)
  , drawsUpdated = stats.drawsUpdated + one wasUpdated
  , drawsFresh = stats.drawsFresh + one (not wasUpdated)
  , drawsInjected = stats.drawsInjected + one injected
  , drawsMissedFit = stats.drawsMissedFit + one (not injected)
  }
  where one yes = if yes then 1 else 0
