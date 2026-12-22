-- | A bounded priority queue: the most valuable element leaves first, and when
-- the queue is full the oldest one is dropped.
module Echidna.Cluster.Queue
  ( PriorityQueue
  , emptyQueue
  , insertBounded
  , popBest
  , queueSize
  , queueItems
  ) where

import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map

data PriorityQueue a = PriorityQueue
  { nextId :: !Int
  , items :: !(Map (Double, Int) a)
    -- ^ Keyed by priority, then by negated arrival number, so that among equal
    -- priorities the maximum is the oldest.
  }

emptyQueue :: PriorityQueue a
emptyQueue = PriorityQueue { nextId = 0, items = Map.empty }

queueSize :: PriorityQueue a -> Int
queueSize q = Map.size q.items

queueItems :: PriorityQueue a -> [a]
queueItems q = Map.elems q.items

-- | Insert with a priority; returns how many elements the bound pushed out.
insertBounded :: Int -> Double -> a -> PriorityQueue a -> (PriorityQueue a, Int)
insertBounded limit priority x q
  | excess > 0 =
      let oldest = take excess (sortOn (negate . snd) (Map.keys items))
      in (q { nextId, items = foldr Map.delete items oldest }, excess)
  | otherwise = (q { nextId, items }, 0)
  where
    nextId = q.nextId + 1
    items = Map.insert (priority, negate q.nextId) x q.items
    excess = Map.size items - max 0 limit

-- | Take the element with the highest priority.
popBest :: PriorityQueue a -> Maybe (a, PriorityQueue a)
popBest q = (\(x, items) -> (x, q { items = items })) <$> Map.maxView q.items
