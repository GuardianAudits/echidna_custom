{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
-- | The sequences that a kind of worker kept, with an index that finds those that began at
-- one state without a look at the others.
--
-- All of it is persistent: a change shares whatever it does not touch with the corpus before
-- it, so a worker can go on with the one it has read while others add to the next one.
module Echidna.Types.Corpus
  ( -- * The corpus
    Corpus(..)
  , CorpusEntry(..)
  , emptyCorpus
  , corpusFromList
  , corpusEntries
  , corpusSize
  , corpusNull
  , insertCorpus
  , deleteCorpus
    -- * Where the sequences began
  , corpusAtSetUp
  , corpusFromState
  , corpusNeededStates
  , clearWays
    -- * Weights
  , maxCorpusWeight
  , medianCorpusWeight
    -- * Single entries
  , corpusElemAt
  , corpusAtWeight
  , selectWeightedEntry
  , selectUniformEntry
  , selectByRankEntry
  , selectHybridEntry
  , rankIndex
    -- * The tree
  , WeightedTree(..)
  , treeSize
  , treeWeight
  , treeEntries
  ) where

import Control.Monad.Random.Strict (MonadRandom, getRandomR)
import Data.Int (Int64)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

import Echidna.Types.SavedState (Link(..))
import Echidna.Types.Tx (Tx)

-- | A sequence of the corpus. The weight and the calls tell entries apart and give their
-- order. The way does not: the same calls with the same weight are there only once.
data CorpusEntry = CorpusEntry
  { weight :: !Int
    -- ^ The number of the sequence that its worker ran, so later ones weigh more
  , txs    :: ![Tx]
    -- ^ The calls after the state where it began
  , way    :: ![Link]
    -- ^ The states that lead there from setUp, the last one first. Empty: it began after setUp.
    -- They can have left the pool
  } deriving (Show)

data Corpus = Corpus
  { allEntries :: !WeightedTree
  , byStart    :: !(IntMap WeightedTree)
    -- ^ The same entries, by the number of the state where they began, and with 'afterSetUp'
    -- those that began after setUp. No tree here is empty
  } deriving (Show)

-- | The key in 'byStart' of what began after setUp. States have numbers from 1 on.
afterSetUp :: Int
afterSetUp = 0

startOf :: CorpusEntry -> Int
startOf entry = case entry.way of
  link : _ -> link.number
  [] -> afterSetUp

emptyCorpus :: Corpus
emptyCorpus = Corpus { allEntries = Leaf, byStart = IntMap.empty }

-- | Sequences with their weights, all begun after setUp
corpusFromList :: [(Int, [Tx])] -> Corpus
corpusFromList = foldl' (\corpus (weight, txs) -> insertCorpus weight txs [] corpus) emptyCorpus

-- | The weights and calls, in ascending order
corpusEntries :: Corpus -> [(Int, [Tx])]
corpusEntries corpus = [ (entry.weight, entry.txs) | entry <- treeEntries corpus.allEntries ]

-- | O(1)
corpusSize :: Corpus -> Int
corpusSize corpus = treeSize corpus.allEntries

-- | O(1)
corpusNull :: Corpus -> Bool
corpusNull corpus = corpusSize corpus == 0

-- | Add a sequence with its weight and the way to where it began, in O(log n). If it is there
-- already with this weight, it gets the new way. The caller evaluates the calls: an entry
-- that is not evaluated keeps much more in memory than them.
insertCorpus :: Int -> [Tx] -> [Link] -> Corpus -> Corpus
insertCorpus weight txs way corpus = case lookupTree weight txs corpus.allEntries of
  -- keep an existing way when the same entry is inserted again from setUp
  Just old | null way && not (null old.way) -> corpus
  existing -> Corpus
    { allEntries = insertTree entry corpus.allEntries
    , byStart = IntMap.alter (Just . insertTree entry . fromMaybe Leaf) start others
    }
    where
    !entry = CorpusEntry { weight, txs, way }
    start = startOf entry
    others = case existing of
      Just old | startOf old /= start -> withoutStart old corpus.byStart
      _ -> corpus.byStart

-- | Remove these sequences with these weights, as far as they are there, in O(log n) for each.
deleteCorpus :: [(Int, [Tx])] -> Corpus -> Corpus
deleteCorpus needless corpus = foldl' without corpus needless
  where
  without :: Corpus -> (Int, [Tx]) -> Corpus
  without now (weight, txs) = case lookupTree weight txs now.allEntries of
    Nothing -> now
    Just old -> Corpus { allEntries = deleteTree weight txs now.allEntries, byStart = withoutStart old now.byStart }

-- | The index without this entry, and without its tree if nothing is left there
withoutStart :: CorpusEntry -> IntMap WeightedTree -> IntMap WeightedTree
withoutStart entry = IntMap.update remaining (startOf entry)
  where
  remaining tree = case deleteTree entry.weight entry.txs tree of
    Leaf -> Nothing
    rest -> Just rest

-- | Only what began after setUp, in O(1).
corpusAtSetUp :: Corpus -> Corpus
corpusAtSetUp = startingAt afterSetUp

-- | Only what began at the state with this number (from 1 on), in O(log s) for s states.
corpusFromState :: Int -> Corpus -> Corpus
corpusFromState = startingAt

startingAt :: Int -> Corpus -> Corpus
startingAt start corpus = case IntMap.lookup start corpus.byStart of
  Nothing -> emptyCorpus
  Just tree -> Corpus { allEntries = tree, byStart = IntMap.singleton start tree }

-- | The numbers of all states on the ways to where the sequences began
corpusNeededStates :: Corpus -> Set Int
corpusNeededStates corpus = foldl' addWay Set.empty $
  concatMap treeEntries $ IntMap.elems $ IntMap.delete afterSetUp corpus.byStart
  where
  addWay :: Set Int -> CorpusEntry -> Set Int
  addWay numbers entry = foldl' (\known link -> Set.insert link.number known) numbers entry.way

-- | The same sequences, all as if they had begun after setUp.
clearWays :: Corpus -> Corpus
clearWays corpus
  | corpusNull corpus = emptyCorpus
  | otherwise = Corpus { allEntries = cleared, byStart = IntMap.singleton afterSetUp cleared }
  where
  !cleared = clear corpus.allEntries
  clear :: WeightedTree -> WeightedTree
  clear = \case
    Leaf -> Leaf
    Node size total entry left right -> Node size total (withoutWay entry) (clear left) (clear right)
  withoutWay :: CorpusEntry -> CorpusEntry
  withoutWay entry = if null entry.way then entry else entry { way = [] }

-- | The highest weight, in O(log n)
maxCorpusWeight :: Corpus -> Maybe Int
maxCorpusWeight corpus = (.weight) <$> treeElemAt (corpusSize corpus - 1) corpus.allEntries

-- | The weight in the middle, of an even number of entries the mean of both there, in O(log n)
medianCorpusWeight :: Corpus -> Maybe Int
medianCorpusWeight corpus = mean <$> weightAt ((size - 1) `div` 2) <*> weightAt (size `div` 2)
  where
  size = corpusSize corpus
  weightAt at = (.weight) <$> treeElemAt at corpus.allEntries
  mean low high = (low + high) `div` 2

-- | The entry at this place of the ascending order, from 0 on, in O(log n). There must be one.
corpusElemAt :: Int -> Corpus -> CorpusEntry
corpusElemAt at corpus = fromMaybe (error "corpusElemAt: no such entry") $ treeElemAt at corpus.allEntries

-- | If each entry took as many numbers as its weight is, in ascending order and from 0 on:
-- the one that has this number, in O(log n). There must be one.
corpusAtWeight :: Int64 -> Corpus -> CorpusEntry
corpusAtWeight number corpus = go number corpus.allEntries
  where
  go :: Int64 -> WeightedTree -> CorpusEntry
  go !at = \case
    Leaf -> error "corpusAtWeight: no such entry"
    Node _ _ entry left right
      | at < before -> go at left
      | at < after -> entry
      | otherwise -> go (at - after) right
      where
      before = treeWeight left
      after = before + chance entry

-- | One entry of a corpus that is not empty, by the weights. Without any weight all have the
-- same chance.
selectWeightedEntry :: MonadRandom m => Corpus -> m CorpusEntry
selectWeightedEntry corpus
  | total <= 0 = selectUniformEntry corpus
  | otherwise = (`corpusAtWeight` corpus) <$> getRandomR (0, total - 1)
  where
  total = treeWeight corpus.allEntries

-- | One entry of a corpus that is not empty, each with the same chance, as in Medusa.
selectUniformEntry :: MonadRandom m => Corpus -> m CorpusEntry
selectUniformEntry corpus = (`corpusElemAt` corpus) <$> getRandomR (0, corpusSize corpus - 1)

-- | One entry of a corpus that is not empty, by its place in the ascending order: the first
-- one has the weight 1, the last one the number of entries. So newer ones come more often,
-- and early ones do not starve.
selectByRankEntry :: MonadRandom m => Corpus -> m CorpusEntry
selectByRankEntry corpus = do
  drawn <- getRandomR (1, triangle $ fromIntegral $ corpusSize corpus)
  pure $ corpusElemAt (fromIntegral (rankIndex drawn) - 1) corpus

-- | By the weights in 85 of 100 cases, else each with the same chance, so that early entries
-- do not starve.
selectHybridEntry :: MonadRandom m => Corpus -> m CorpusEntry
selectHybridEntry corpus = do
  r <- getRandomR (0 :: Int, 19)
  if r < 3 then selectUniformEntry corpus else selectWeightedEntry corpus

-- | The sum of the numbers from 1 to this one
triangle :: Int64 -> Int64
triangle k = k * (k + 1) `div` 2

-- | The rank k that has this number (from 1 on), when rank 1 takes one number, rank 2 the next
-- two, and so on: @triangle (k - 1) < number <= triangle k@. The square root only says where
-- to look, and whole numbers decide.
rankIndex :: Int64 -> Int64
rankIndex number = settle $ max 1 $ floor $ (sqrt (1 + 8 * fromIntegral number :: Double) - 1) / 2
  where
  settle :: Int64 -> Int64
  settle k
    | triangle k < number = settle (k + 1)
    | k > 1 && triangle (k - 1) >= number = settle (k - 1)
    | otherwise = k

-- | A search tree in the order of the weights and the calls. No side of a node has more than
-- 'maxRatio' times as many entries as the other one, as in "Data.Set".
data WeightedTree
  = Leaf
  | Node
      !Int          -- ^ How many entries it has, see 'treeSize'
      !Int64        -- ^ The sum of their weights, see 'treeWeight'
      !CorpusEntry
      !WeightedTree -- ^ The entries before this one
      !WeightedTree -- ^ The entries after it
  deriving (Show)

-- | O(1)
treeSize :: WeightedTree -> Int
treeSize = \case
  Leaf -> 0
  Node size _ _ _ _ -> size

-- | The sum of all weights, where one below 0 counts as 0, in O(1)
treeWeight :: WeightedTree -> Int64
treeWeight = \case
  Leaf -> 0
  Node _ total _ _ _ -> total

chance :: CorpusEntry -> Int64
chance entry = fromIntegral $ max 0 entry.weight

-- | In ascending order
treeEntries :: WeightedTree -> [CorpusEntry]
treeEntries tree = go tree []
  where
  go :: WeightedTree -> [CorpusEntry] -> [CorpusEntry]
  go Leaf rest = rest
  go (Node _ _ entry left right) rest = go left (entry : go right rest)

treeElemAt :: Int -> WeightedTree -> Maybe CorpusEntry
treeElemAt !at = \case
  Leaf -> Nothing
  Node _ _ entry left right -> case compare at (treeSize left) of
    LT -> treeElemAt at left
    EQ -> Just entry
    GT -> treeElemAt (at - treeSize left - 1) right

-- | Where these are, seen from an entry. The calls are only looked at when the weights are the same.
compareWith :: Int -> [Tx] -> CorpusEntry -> Ordering
compareWith weight txs entry = compare weight entry.weight <> compare txs entry.txs

lookupTree :: Int -> [Tx] -> WeightedTree -> Maybe CorpusEntry
lookupTree weight txs = go
  where
  go :: WeightedTree -> Maybe CorpusEntry
  go = \case
    Leaf -> Nothing
    Node _ _ entry left right -> case compareWith weight txs entry of
      LT -> go left
      EQ -> Just entry
      GT -> go right

-- | Add an entry, in place of the one with the same weight and calls.
insertTree :: CorpusEntry -> WeightedTree -> WeightedTree
insertTree new = go
  where
  go :: WeightedTree -> WeightedTree
  go = \case
    Leaf -> node new Leaf Leaf
    Node _ _ entry left right -> case compareWith new.weight new.txs entry of
      LT -> balance entry (go left) right
      EQ -> node new left right
      GT -> balance entry left (go right)

deleteTree :: Int -> [Tx] -> WeightedTree -> WeightedTree
deleteTree weight txs = go
  where
  go :: WeightedTree -> WeightedTree
  go = \case
    Leaf -> Leaf
    Node _ _ entry left right -> case compareWith weight txs entry of
      LT -> balance entry (go left) right
      EQ -> glue left right
      GT -> balance entry left (go right)

-- | Both trees in one, where all of the first come before all of the second.
glue :: WeightedTree -> WeightedTree -> WeightedTree
glue Leaf right = right
glue left Leaf = left
glue left@(Node _ _ a la ra) right@(Node _ _ b lb rb)
  | treeSize left > treeSize right = let (entry, rest) = splitLast a la ra in balance entry rest right
  | otherwise = let (entry, rest) = splitFirst b lb rb in balance entry left rest

-- | The first entry of the tree with this root and these sides, and the others
splitFirst :: CorpusEntry -> WeightedTree -> WeightedTree -> (CorpusEntry, WeightedTree)
splitFirst entry left right = case left of
  Leaf -> (entry, right)
  Node _ _ e l r -> let (first, rest) = splitFirst e l r in (first, balance entry rest right)

-- | The last entry of the tree with this root and these sides, and the others
splitLast :: CorpusEntry -> WeightedTree -> WeightedTree -> (CorpusEntry, WeightedTree)
splitLast entry left right = case right of
  Leaf -> (entry, left)
  Node _ _ e l r -> let (final, rest) = splitLast e l r in (final, balance entry left rest)

-- | A node over two sides that are balanced against each other
node :: CorpusEntry -> WeightedTree -> WeightedTree -> WeightedTree
node entry left right = Node
  (treeSize left + treeSize right + 1) (treeWeight left + treeWeight right + chance entry) entry left right

-- | One side can have so many times the entries of the other one
maxRatio :: Int
maxRatio = 3

-- | If the inner part of the bigger side has so many times the entries of the outer one, it is
-- split. With 3 and 2 one turn is always enough after a change by one entry, as "Data.Set" has it.
innerRatio :: Int
innerRatio = 2

-- | 'node' for two sides of which one has changed by one entry since they were balanced
balance :: CorpusEntry -> WeightedTree -> WeightedTree -> WeightedTree
balance entry left right
  | treeSize left + treeSize right <= 1 = node entry left right
  | treeSize right > maxRatio * treeSize left = turnLeft entry left right
  | treeSize left > maxRatio * treeSize right = turnRight entry left right
  | otherwise = node entry left right

turnLeft :: CorpusEntry -> WeightedTree -> WeightedTree -> WeightedTree
turnLeft entry left right = case right of
  Node _ _ e inner outer
    | treeSize inner < innerRatio * treeSize outer -> node e (node entry left inner) outer
    | Node _ _ middle l r <- inner -> node middle (node entry left l) (node e r outer)
  _ -> node entry left right

turnRight :: CorpusEntry -> WeightedTree -> WeightedTree -> WeightedTree
turnRight entry left right = case left of
  Node _ _ e outer inner
    | treeSize inner < innerRatio * treeSize outer -> node e outer (node entry inner right)
    | Node _ _ middle l r <- inner -> node middle (node e outer l) (node entry r right)
  _ -> node entry left right
