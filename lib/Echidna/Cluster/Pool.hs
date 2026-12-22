{-# LANGUAGE DeriveAnyClass #-}

-- | The import pool: verified sequences from other shards, each waiting to be
-- mixed into a generated sequence. An import is used once (or @importUses@
-- times) and then goes. Its gain is in the first use: what it leads to enters
-- the corpus together with it, and in measurements every further use found less
-- than a sequence without an import.
module Echidna.Cluster.Pool
  ( ImportId
  , ImportPool(..)
  , PoolEntry(..)
  , emptyPool
  , admit
  , draw
  , recordSuccess
  , poolCount
  , mixInto
  , insertInto
  ) where

import Control.Monad.Random.Strict (MonadRandom, getRandomR)
import Data.Aeson (FromJSON, ToJSON)
import Data.Bifunctor (first)
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing, Down(..))
import Data.Text (Text)
import GHC.Generics (Generic)

import Echidna.Types.Tx (Tx)

-- | The number the hub gave to the sequence.
type ImportId = Int

data PoolEntry = PoolEntry
  { txs :: ![Tx]
  , handler :: !Text
  , uses :: !Int
    -- ^ Generated sequences that contained it
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

data ImportPool = ImportPool
  { entries :: !(Map ImportId PoolEntry)
  , used :: !Int
    -- ^ Generated sequences with an import
  , paidOff :: !Int
    -- ^ Those in which an own handler found something new after the import
  , retired :: !Int
    -- ^ Imports that had all their uses
  , evicted :: !Int
    -- ^ Dropped to make room
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

emptyPool :: ImportPool
emptyPool = ImportPool { entries = Map.empty, used = 0, paidOff = 0, retired = 0, evicted = 0 }

poolCount :: ImportPool -> Int
poolCount pool = Map.size pool.entries

-- | Add an import. A full pool makes room by dropping the most used entry,
-- among equals the oldest one.
admit :: Int -> ImportId -> Text -> [Tx] -> ImportPool -> ImportPool
admit limit ident handler txs pool
  | limit <= 0 = pool { evicted = pool.evicted + 1 }
  | Map.member ident pool.entries = pool
  | Map.size pool.entries < limit = pool { entries = insertNew pool.entries }
  | otherwise = pool { entries = insertNew (Map.delete victim pool.entries)
                     , evicted = pool.evicted + 1 }
  where
    insertNew = Map.insert ident PoolEntry { txs, handler, uses = 0 }
    victim = fst $ minimumBy (comparing (\(i, e) -> (Down e.uses, i))) (Map.toList pool.entries)

-- | Take an import for a random number in [0, 1), all being equally likely. One
-- that has had @limit@ uses with this one is gone at once, so that no other
-- worker takes it as well.
draw :: Int -> Double -> ImportPool -> Maybe ((ImportId, PoolEntry), ImportPool)
draw limit r pool
  | n == 0 = Nothing
  | entry.uses + 1 >= limit =
      Just ((ident, entry), pool' { entries = Map.deleteAt ix pool.entries, retired = pool.retired + 1 })
  | otherwise =
      Just ((ident, entry), pool' { entries = Map.insert ident entry { uses = entry.uses + 1 } pool.entries })
  where
    n = Map.size pool.entries
    ix = max 0 (min (n - 1) (floor (r * fromIntegral n)))
    (ident, entry) = Map.elemAt ix pool.entries
    pool' = pool { used = pool.used + 1 }

-- | An own handler found something new after an import.
recordSuccess :: ImportPool -> ImportPool
recordSuccess pool = pool { paidOff = pool.paidOff + 1 }

-- | Spread a whole import over an own sequence, every order-preserving way being
-- equally likely. Neither loses a call or changes its order: a deposit stays
-- before the borrow that needs it. Also returns the position after the last
-- call of the import.
mixInto :: MonadRandom m => [a] -> [a] -> m ([a], Int)
mixInto imported own = go 0 (length imported) (length own) imported own
  where
  go n _ _ [] ys = pure (ys, n)
  go n a _ xs [] = pure (xs, n + a)
  go n a b (x:xs) (y:ys) = do
    r <- getRandomR (1, a + b)
    if r <= a
      then first (x :) <$> go (n + 1) (a - 1) b xs (y:ys)
      else first (y :) <$> go (n + 1) a (b - 1) (x:xs) ys

-- | Put a whole import between two calls of an own sequence, or at one of its
-- ends. For an import with waits, which depends on the time between its calls.
insertInto :: MonadRandom m => [a] -> [a] -> m ([a], Int)
insertInto imported own = do
  at <- getRandomR (0, length own)
  let (before, after) = splitAt at own
  pure (before <> imported <> after, at + length imported)
