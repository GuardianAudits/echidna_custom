module Tests.SavedState (savedStateTests) where

import Control.Monad (forM_)
import Control.Monad.ST (stToIO)
import Data.List (foldl')
import Data.Map.Strict qualified as Map
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, testCase, (@?=))

import EVM.ABI (AbiValue(..))

import Echidna.Exec (initialVM)
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.SavedState
  ( FrontierLane(..), Link(..), SavedState(..), StartPool(..), addStateWith, emptyPool, nearest, ofNoPool
  , refreshPool, refreshPoolKeepingBeginnings, useState )
import Echidna.Types.Tx (Tx, basicTx, maxGasPerBlock)

savedStateTests :: TestTree
savedStateTests = testGroup "Saved states"
  [ testGroup "Refresh"
      [ poolCase "the clock only goes forward" $ \leave ->
          forM_ refreshes $ \(name, refresh) -> forM_ [emptyPool, usedPool leave] $ \pool -> do
            (refresh 1000 900 pool).clock @?= pool.clock + 1
            assertAscending name $ (.clock) <$> take 5 (iterate (refresh 1000 900) pool)

      , poolCase "no state gets a number that was given before" $ \leave ->
          forM_ refreshes $ \(name, refresh) -> do
            let pool = usedPool leave
                fill old = foldl' (\now lane -> leave lane 10 [7] [] now) old [NoFrontier, BreakLane, DiverseLane]
                epochs = take 4 $ iterate (fill . refresh 1000 900) pool
            length <$> map (.states) epochs @?= [4, 3, 3, 3]
            assertAscending name $ concatMap (Map.keys . (.states)) epochs
            forM_ (drop 1 epochs) $ \epoch ->
              assertBool (name <> ": an old number") $ all (> pool.clock) $ Map.keys epoch.states

      , poolCase "a way from before never leads to a state that came after" $ \leave ->
          forM_ refreshes $ \(_, refresh) -> do
            let pool = usedPool leave
                -- so many that numbers from 1 on would meet all the old ones
                later = iterate (leave NoFrontier 100 [7] []) (refresh 1000 900 pool) !! (pool.clock + 1)
            Map.size later.states @?= pool.clock + 1
            forM_ [(1, [1]), (2, [1, 2, 3]), (3, [1, 2, 3, 4]), (4, [5])] $ \(at, fromSetUp) -> do
              found pool (wayOf at pool) @?= (Just at, [])
              found later (wayOf at pool) @?= (Nothing, call <$> fromSetUp)

      , poolCase "a sequence that began before leaves states that are found, then all its calls" $ \leave -> do
          let pool = usedPool leave
              after = leave NoFrontier 1 [6] (wayOf 3 pool) (refreshPool 1000 900 pool)
              left = after.clock
              way = wayOf left after
              without = leave NoFrontier 1 [7] [] after
          found after way @?= (Just left, [])
          Map.keys without.states @?= [left + 1]
          found without way @?= (Nothing, call <$> [1, 2, 3, 4, 6])

      , poolCase "states, lanes and beginnings are gone, and a new epoch is noted" $ \leave -> do
          let pool = usedPool leave
              fresh = refreshPool 1000 900 pool
          -- there was something to clear
          (Map.size pool.states, Map.size pool.beginnings, pool.frontier, pool.diverseFrontier) @?= (4, 1, [1], [2])
          assertNoStates fresh
          fresh.beginnings @?= Map.empty
          (fresh.staleSinceSec, fresh.milestonePts, fresh.epochCount) @?= (1000, 900, pool.epochCount + 1)
          (refreshPool 2000 950 fresh).epochCount @?= pool.epochCount + 2

      , poolCase "the other refresh differs only in the beginnings, which stay" $ \leave -> do
          let pool = usedPool leave
              fresh = refreshPoolKeepingBeginnings 1000 900 pool
          fresh.beginnings @?= pool.beginnings
          assertNoStates fresh
          assertBool "the clock did not go forward" $ fresh.clock > pool.clock
          (fresh.staleSinceSec, fresh.milestonePts, fresh.epochCount) @?= (1000, 900, pool.epochCount + 1)
      ]

  , testGroup "Lanes"
      [ poolCase "the break lane pins the last 4 states" $ \leave -> do
          let pool = times 5 (leave BreakLane 10 [1] []) emptyPool
          pool.frontier @?= [5, 4, 3, 2]
          pool.diverseFrontier @?= []
          Map.keys pool.states @?= [1 .. 5]

      , poolCase "no state of the break lane leaves while there are others" $ \leave -> do
          let pinned = times 4 (leave BreakLane 5 [1] []) emptyPool
              pool = times 3 (leave NoFrontier 5 [2] []) pinned
          Map.keys pool.states @?= [1, 2, 3, 4, 7]
          pool.frontier @?= [4, 3, 2, 1]

      , poolCase "with only pinned states the one left alone the longest leaves the lane too" $ \leave -> do
          let pool = times 3 (leave BreakLane 2 [1] []) emptyPool
          Map.keys pool.states @?= [2, 3]
          pool.frontier @?= [3, 2]

      , poolCase "the diverse lane pins the last 4 states" $ \leave -> do
          let pool = times 5 (leave DiverseLane 10 [1] []) emptyPool
          pool.diverseFrontier @?= [5, 4, 3, 2]
          pool.frontier @?= []
          Map.keys pool.states @?= [1 .. 5]

      , poolCase "the diverse lane has one state for each first ancestor, the last one" $ \leave -> do
          let roots = times 2 (leave DiverseLane 10 [1] []) emptyPool
              child = leave DiverseLane 10 [2] (wayOf 1 roots) roots
              grandchild = leave DiverseLane 10 [3] (wayOf 3 child) child
          roots.diverseFrontier @?= [2, 1]
          child.diverseFrontier @?= [3, 2]
          grandchild.diverseFrontier @?= [4, 2]
          -- they left the lane, not the pool
          Map.keys grandchild.states @?= [1 .. 4]

      , poolCase "no state of the diverse lane leaves while there are others" $ \leave -> do
          let pinned = times 4 (leave DiverseLane 5 [1] []) emptyPool
              pool = times 3 (leave NoFrontier 5 [2] []) pinned
          Map.keys pool.states @?= [1, 2, 3, 4, 7]
          pool.diverseFrontier @?= [4, 3, 2, 1]
      ]

  , testGroup "Eviction"
      [ poolCase "the state that was left alone the longest leaves, and a use spares it" $ \leave -> do
          let more = leave NoFrontier 3 [1] []
              three = times 3 more emptyPool
              used = useState (three.states Map.! 1) three
          Map.keys (more three).states @?= [2, 3, 4]
          -- the use took number 4
          Map.keys . (.states) <$> take 4 (iterate more used) @?= [[1, 2, 3], [1, 3, 5], [1, 5, 6], [5, 6, 7]]

      , poolCase "a pinned state stays, though it was left alone longer than the others" $ \leave -> do
          let pool = leave BreakLane 3 [1] [] emptyPool
              more = leave NoFrontier 3 [1] []
          Map.keys . (.states) <$> take 5 (iterate more pool) @?= [[1], [1, 2], [1, 2, 3], [1, 3, 4], [1, 4, 5]]
      ]
  ]

-- | Leave a state in a pool of at most so many, with these calls since the last state on the way
type Leave = FrontierLane -> Int -> [Int] -> [Link] -> StartPool -> StartPool

-- | A test of pools. All states have the same VM, which no pool looks at.
poolCase :: String -> (Leave -> Assertion) -> TestTree
poolCase name check = testCase name $ do
  vm <- stToIO $ initialVM False
  check $ \lane most since way -> addStateWith lane most (call <$> since) (ofNoPool vm []) { way }

-- | Both ways to refresh, for what they have in common
refreshes :: [(String, Int -> Int -> StartPool -> StartPool)]
refreshes = [("refreshPool", refreshPool), ("refreshPoolKeepingBeginnings", refreshPoolKeepingBeginnings)]

-- | A pool with something in every field. The states 1, 2 and 3 follow each other, 4 stands alone,
-- and a sequence of the corpus began at the third one.
usedPool :: Leave -> StartPool
usedPool leave = (useState (four.states Map.! 2) four)
  { beginnings = Map.singleton (EchidnaDeep, (1, [call 8])) (wayOf 3 four)
  , staleSinceSec = 100
  , milestonePts = 300
  , epochCount = 2
  }
  where
  one = leave BreakLane 10 [1] [] emptyPool
  two = leave DiverseLane 10 [2, 3] (wayOf 1 one) one
  three = leave NoFrontier 10 [4] (wayOf 2 two) two
  four = leave NoFrontier 10 [5] [] three

wayOf :: Int -> StartPool -> [Link]
wayOf at pool = (pool.states Map.! at).way

-- | 'nearest', with the number of the state in place of it
found :: StartPool -> [Link] -> (Maybe Int, [Tx])
found pool way = (numberOf <$> start, between)
  where
  (start, between) = nearest pool way
  numberOf saved = case saved.way of
    link : _ -> link.number
    [] -> 0

call :: Int -> Tx
call n = basicTx "f" [AbiUInt 256 (fromIntegral n)] 0x10000 0x20000 maxGasPerBlock (0, 0)

times :: Int -> (a -> a) -> a -> a
times n f start = iterate f start !! n

assertAscending :: String -> [Int] -> Assertion
assertAscending name numbers = assertBool (name <> ": " <> show numbers) $ and $ zipWith (<) numbers (drop 1 numbers)

assertNoStates :: StartPool -> Assertion
assertNoStates pool = (Map.keys pool.states, pool.frontier, pool.diverseFrontier) @?= ([], [], [])
