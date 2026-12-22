{-# LANGUAGE DeriveAnyClass #-}

-- | The import pool: verified sequences from other shards that serve as the
-- start of generated sequences. An import is on trial until one of this
-- shard's own handlers finds something new after it.
module Echidna.Cluster.Pool
  ( ImportId
  , ImportPool(..)
  , PoolEntry(..)
  , emptyPool
  , admit
  , choose
  , markUsed
  , recordOutcome
  , poolCount
  ) where

import Data.Aeson (FromJSON, ToJSON)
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
    -- ^ Times a generated sequence started with it
  , successes :: !Int
    -- ^ Times an own handler found something new after it
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

data ImportPool = ImportPool
  { entries :: !(Map ImportId PoolEntry)
  , expired :: !Int
    -- ^ Dropped at the end of the trial period
  , evicted :: !Int
    -- ^ Dropped to make room
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

emptyPool :: ImportPool
emptyPool = ImportPool { entries = Map.empty, expired = 0, evicted = 0 }

poolCount :: ImportPool -> Int
poolCount pool = Map.size pool.entries

-- | Add an import. A full pool makes room by dropping the entry with the
-- fewest successes; among those the most used, then the oldest one.
admit :: Int -> ImportId -> Text -> [Tx] -> ImportPool -> ImportPool
admit limit ident handler txs pool
  | limit <= 0 = pool { evicted = pool.evicted + 1 }
  | Map.member ident pool.entries = pool
  | Map.size pool.entries < limit = pool { entries = insertNew pool.entries }
  | otherwise = pool { entries = insertNew (Map.delete victim pool.entries)
                     , evicted = pool.evicted + 1 }
  where
    insertNew = Map.insert ident PoolEntry { txs, handler, uses = 0, successes = 0 }
    victim = fst $ minimumBy (comparing worth) (Map.toList pool.entries)
    worth (i, e) = (e.successes, Down e.uses, i)

-- | Pick an import for a random number in [0, 1), weighted by its successes.
choose :: Double -> ImportPool -> Maybe (ImportId, PoolEntry)
choose r pool = go (r * sum (weight <$> pool.entries)) (Map.toList pool.entries)
  where
    go _ [] = Nothing
    go _ [x] = Just x
    go left (x@(_, e):xs)
      | left < weight e = Just x
      | otherwise = go (left - weight e) xs
    weight e = fromIntegral (1 + min maxBonus e.successes) :: Double
    -- no single import may take over the generation
    maxBonus = 9

markUsed :: ImportId -> ImportPool -> ImportPool
markUsed ident pool =
  pool { entries = Map.adjust (\e -> e { uses = e.uses + 1 }) ident pool.entries }

-- | Account for a finished sequence that started with the import. It is
-- dropped once it was used @trialUses@ times without a single success.
recordOutcome :: Int -> ImportId -> Bool -> ImportPool -> ImportPool
recordOutcome trialUses ident paidOff pool = case Map.lookup ident pool.entries of
  Nothing -> pool
  Just e
    | paidOff ->
        pool { entries = Map.insert ident e { successes = e.successes + 1 } pool.entries }
    | e.successes == 0 && e.uses >= trialUses ->
        pool { entries = Map.delete ident pool.entries, expired = pool.expired + 1 }
    | otherwise -> pool
