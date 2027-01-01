-- | The corpus with its index, see "Echidna.Types.Corpus". No contract runs here.
module Tests.Corpus (corpusTests) where

import Control.Exception (evaluate)
import Control.Monad (forM_, replicateM)
import Control.Monad.Random.Strict (Rand, StdGen, evalRand, mkStdGen)
import Data.Int (Int64)
import Data.IntMap.Strict qualified as IntMap
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import GHC.Clock (getMonotonicTimeNSec)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, chooseInt, conjoin, counterexample, forAllShrink, frequency, shrinkList, testProperty, vectorOf)

import EVM.ABI (AbiValue(..))

import Echidna.Types.Corpus
import Echidna.Types.SavedState (Link(..))
import Echidna.Types.Tx (Tx, basicTx, maxGasPerBlock)

corpusTests :: TestTree
corpusTests = testGroup "Corpus" [ structureTests, selectionTests, speedTests ]

-- * The tree and the index

-- | What a corpus should have: the way for each weight with its calls
type Model = Map (Int, [Tx]) [Link]

data Change
  = Insert Int [Int] [Int] -- ^ the weight, the calls, and the numbers of the states on the way
  | Delete [(Int, [Int])]
  | Clear
  deriving (Show)

-- | Few different ones, so that many meet an entry that is there
genChange :: Gen Change
genChange = frequency
  [ (12, Insert <$> genWeight <*> upTo 2 (chooseInt (0, 3)) <*> upTo 3 (chooseInt (1, 5)))
  , (4, Delete <$> upTo 8 ((,) <$> genWeight <*> upTo 2 (chooseInt (0, 3))))
  , (1, pure Clear)
  ]
  where
  genWeight = chooseInt (-1, 6)

upTo :: Int -> Gen a -> Gen [a]
upTo most gen = chooseInt (0, most) >>= (`vectorOf` gen)

change :: (Model, Corpus) -> Change -> (Model, Corpus)
change (model, corpus) = \case
  Insert number calls states ->
    let (sequence', links) = (call <$> calls, wayBy states)
        keepWay new old = if null new && not (null old) then old else new
    in (Map.insertWith keepWay (number, sequence') links model, insertCorpus number sequence' links corpus)
  Delete numbered ->
    let needless = fmap (map call) <$> numbered
    in (foldr Map.delete model needless, deleteCorpus needless corpus)
  Clear -> ([] <$ model, clearWays corpus)

-- | All that has to hold for a corpus with these entries, each with its name
sound :: Model -> Corpus -> [(String, Bool)]
sound model corpus =
  [ ("the entries", contents corpus.allEntries == entries)
  , ("their list", corpusEntries corpus == Map.keys model)
  , ("strictly ascending", and $ zipWith (<) (corpusEntries corpus) (drop 1 $ corpusEntries corpus))
  , ("how many there are", (corpusSize corpus, corpusNull corpus) == (Map.size model, Map.null model))
  , ("the numbers in the nodes", all countsHold trees)
  , ("the balance", all isBalanced trees)
  , ("the height", all isFlat trees)
  , ("no empty tree in the index", all ((> 0) . treeSize) corpus.byStart)
  , ("the index", IntMap.map contents corpus.byStart == index)
  , ("what began after setUp", contents (corpusAtSetUp corpus).allEntries == beganAt 0)
  , ("what began at a state", and [ contents (corpusFromState at corpus).allEntries == beganAt at | at <- [1 .. 6] ])
  , ("the index of a part", and
      [ IntMap.map contents part.byStart == IntMap.filterWithKey (\start _ -> start == at) index
      | (at, part) <- (0, corpusAtSetUp corpus) : [ (at, corpusFromState at corpus) | at <- [1 .. 6] ] ])
  , ("the states that it needs", corpusNeededStates corpus == Set.fromList (concatMap (map (.number)) $ Map.elems model))
  , ("the highest weight", maxCorpusWeight corpus == (fst <$> Set.lookupMax keys))
  , ("the median", medianCorpusWeight corpus == if Set.null keys then Nothing else Just median)
  ]
  where
  entries = Map.toAscList model
  keys = Map.keysSet model
  trees = corpus.allEntries : IntMap.elems corpus.byStart
  index = IntMap.fromListWith (flip (<>)) [ (startOf way, [entry]) | entry@(_, way) <- entries ]
  beganAt at = [ entry | entry@(_, way) <- entries, startOf way == at ]
  startOf = \case
    link : _ -> link.number
    [] -> 0
  weightAt at = fst $ Set.elemAt at keys
  median = (weightAt ((Set.size keys - 1) `div` 2) + weightAt (Set.size keys `div` 2)) `div` 2

contents :: WeightedTree -> [((Int, [Tx]), [Link])]
contents tree = [ ((entry.weight, entry.txs), entry.way) | entry <- treeEntries tree ]

countsHold :: WeightedTree -> Bool
countsHold tree = case tree of
  Leaf -> True
  Node _ _ _ left right ->
    treeSize tree == length (treeEntries tree)
      && treeWeight tree == sum [ fromIntegral $ max 0 entry.weight | entry <- treeEntries tree ]
      && countsHold left && countsHold right

isBalanced :: WeightedTree -> Bool
isBalanced = \case
  Leaf -> True
  Node _ _ _ left right ->
    let (l, r) = (treeSize left, treeSize right)
    in (l + r <= 1 || (l <= 3 * r && r <= 3 * l)) && isBalanced left && isBalanced right

-- | Each side has at most three quarters of what is below a node.
isFlat :: WeightedTree -> Bool
isFlat tree = fromIntegral (height tree) <= logBase (4 / 3) (fromIntegral (treeSize tree) + 1 :: Double)
  where
  height :: WeightedTree -> Int
  height = \case
    Leaf -> 0
    Node _ _ _ left right -> 1 + max (height left) (height right)

structureTests :: TestTree
structureTests = testGroup "Structure"
  [ testProperty "after every change the tree and the index have what was put in" $
      forAllShrink (upTo 80 genChange) (shrinkList $ const []) $ \changes ->
        conjoin
          [ counterexample ("after " <> show made <> " changes: " <> name) holds
          | (made, (model, corpus)) <- zip [0 :: Int ..] $ scanl change (Map.empty, emptyCorpus) changes
          , (name, holds) <- sound model corpus ]

  , testCase "it stays balanced whatever the order is" $ do
      let steps =
            [ [ Insert n [n] [1 + n `mod` 6 | odd n] | n <- [1 .. 2000] ]
            , [ Insert n [n] [1 + n `mod` 6 | odd n] | n <- [0, -1 .. -1000] ]
            , [ Delete [ (n, [n]) | n <- [-1000 .. 500] ] ]
            , [ Delete [ (n, [n]) | n <- [500 .. 2000], n `mod` 3 /= 0 ] ]
            , [ Insert (n * 7919 `mod` 2003) [n] [1, 2] | n <- [1 .. 2000] ]
            , [ Clear ]
            , [ Delete [ (n, [n]) | n <- [2000, 1999 .. 501] ] ]
            ]
      forM_ (drop 1 $ scanl (foldl' change) (Map.empty, emptyCorpus) steps) $ \(model, corpus) ->
        forM_ (sound model corpus) $ uncurry assertBool

  , testCase "the same calls with the same weight are there once, with the last way" $ do
      let first = insertCorpus 5 [call 1] (wayBy [3, 1]) $ corpusFromList [(5, [call 2])]
          starts :: Corpus -> [(Int, Int)]
          starts corpus = IntMap.toList $ treeSize <$> corpus.byStart
      starts first @?= [(0, 1), (3, 1)]
      let second = insertCorpus 5 [call 1] (wayBy [4]) first
      starts second @?= [(0, 1), (4, 1)]
      corpusEntries second @?= [(5, [call 1]), (5, [call 2])]
      corpusNeededStates second @?= Set.fromList [4]
      -- the one before is what it was
      corpusNeededStates first @?= Set.fromList [1, 3]
      -- another weight is another entry
      corpusSize (insertCorpus 6 [call 1] (wayBy [4]) second) @?= 3

  , testCase "nothing is in an empty corpus" $ do
      forM_ (sound Map.empty emptyCorpus) $ uncurry assertBool
      forM_ (sound Map.empty $ deleteCorpus [(1, [call 1])] emptyCorpus) $ uncurry assertBool
      forM_ (sound Map.empty $ deleteCorpus [(1, [call 1])] $ insertCorpus 1 [call 1] (wayBy [2]) emptyCorpus) $ uncurry assertBool
  ]

-- * How entries are chosen

selectionTests :: TestTree
selectionTests = testGroup "Selection"
  [ testCase "each entry has as many numbers as its weight" $
      -- those without a weight have none
      map ((.weight) . (`corpusAtWeight` withWeights [0, 10, -3, 2, 1, 5, 0])) [0 .. 17]
        @?= concat [ replicate n n | n <- [1, 2, 5, 10] ]

  , testCase "each entry has as many numbers as its rank" $ do
      -- up to N entries the numbers are those up to N * (N + 1) / 2, so this has all N up to 200
      map rankIndex [1 .. triangle 200] @?= concat [ replicate (fromIntegral k) k | k <- [1 .. 200] ]
      let wrong = [ k | k <- [1 .. 100_000] <> [2_000_000_000 - 1000 .. 2_000_000_000]
                      , rankIndex (triangle (k - 1) + 1) /= k || rankIndex (triangle k) /= k ]
      wrong @?= []

  , testCase "the share of each entry is what it should be" $ do
      let weights = [1, 2, 5, 10, 20, 50, 100, 200]
          corpus = withWeights weights
          draws = 40_000 :: Int
          byWeight = [ fromIntegral n / fromIntegral (sum weights) | n <- weights ]
          uniform = replicate 8 (1 / 8)
          selectors :: [(String, Corpus -> Rand StdGen CorpusEntry, [Double])]
          selectors =
            [ ("weighted", selectWeightedEntry, byWeight)
            , ("uniform", selectUniformEntry, uniform)
            , ("rank", selectByRankEntry, [ k / 36 | k <- [1 .. 8] ])
            , ("hybrid", selectHybridEntry, zipWith (\u w -> 0.15 * u + 0.85 * w) uniform byWeight)
            ]
      forM_ selectors $ \(name, select, shares) -> do
        let drawn = evalRand (replicateM draws $ select corpus) (mkStdGen 1)
            counts = Map.fromListWith (+) [ (entry.weight, 1 :: Int) | entry <- drawn ]
        sum counts @?= draws
        forM_ (zip weights shares) $ \(number, share) -> do
          let expected = fromIntegral draws * share
              got = fromIntegral $ Map.findWithDefault 0 number counts
          assertBool (name <> ", weight " <> show number <> ": " <> show (expected, got)) $
            abs (got - expected) <= 4 * sqrt (expected * (1 - share))

  , testCase "without any weight each entry has the same chance" $
      forM_ [selectWeightedEntry, selectHybridEntry] $ \select -> do
        let corpus = corpusFromList [ (0, [call n]) | n <- [1 .. 5] ]
            drawn = evalRand (replicateM 1000 $ select corpus) (mkStdGen 1) :: [CorpusEntry]
        Set.size (Set.fromList $ (.txs) <$> drawn) @?= 5
  ]
  where
  withWeights :: [Int] -> Corpus
  withWeights weights = corpusFromList [ (number, [call n]) | (n, number) <- zip [1 ..] weights ]
  triangle :: Int64 -> Int64
  triangle k = k * (k + 1) `div` 2

-- * Speed

speedTests :: TestTree
speedTests = testCase "10,000 entries from 64 states are no work" $ do
  before <- getMonotonicTimeNSec
  let add built n = insertCorpus n [call n] (wayBy [1 + n `mod` 64]) built
      corpus = foldl' add emptyCorpus [1 .. entries]
      total :: (Corpus -> Rand StdGen CorpusEntry) -> Int
      total select = sum [ entry.weight | entry <- evalRand (replicateM entries $ select corpus) (mkStdGen 1) ]
      selectors :: [Corpus -> Rand StdGen CorpusEntry]
      selectors = [selectHybridEntry, selectByRankEntry]
  forM_ selectors $ \select -> evaluate (total select) >>= assertBool "nothing was chosen" . (> 0)
  -- each state has 156 or 157 of them
  found <- evaluate $ sum [ corpusSize $ corpusFromState (1 + n `mod` 64) corpus | n <- [1 .. entries] ]
  after <- getMonotonicTimeNSec
  found @?= sum [ size * size | at <- [0 .. 63], let size = length (filter ((== at) . (`mod` 64)) [1 .. entries]) ]
  let seconds = fromIntegral (after - before) / 1_000_000_000 :: Double
  assertBool ("it took " <> show seconds <> " seconds") $ seconds < 2
  where
  entries = 10_000 :: Int

-- * Helpers

-- | A way by these states, the last one first
wayBy :: [Int] -> [Link]
wayBy states = [ Link { number, callsTo = [call number] } | number <- states ]

call :: Int -> Tx
call n = basicTx "f" [AbiUInt 256 (fromIntegral n)] 0x10000 0x20000 maxGasPerBlock (0, 0)
