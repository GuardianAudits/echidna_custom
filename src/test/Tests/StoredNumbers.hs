-- | The numbers that workers of deep kinds remember from the storage, and where they put
-- them, see 'Echidna.Execution.withStoredValue'.
module Tests.StoredNumbers (storedNumbersTests) where

import Control.Monad (forM_, replicateM)
import Control.Monad.Random.Strict (MonadRandom, Rand, StdGen, evalRand, getRandom, getRandomR, mkStdGen)
import Control.Monad.State.Strict (evalStateT)
import Data.Vector qualified as V
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import EVM.ABI (AbiType(..), AbiValue(..))
import EVM.Types (W256)

import Echidna.ABI (GenDict(..), emptyDict, shrinkAbiValue)
import Echidna.Execution (rememberStored, withStoredValue)
import Echidna.Types.Campaign (WorkerState(..), initialWorkerState)
import Echidna.Types.Core (CoreKind(..), Rules(..), rulesOf)
import Echidna.Types.Tx (Tx, basicTx)

storedNumbersTests :: TestTree
storedNumbersTests = testGroup "Stored numbers"
  [ testGroup "What is remembered"
      [ testCase "the newest first, each value once at its last write" $ do
          rememberStored [] [3, 2, 1] @?= [3, 2, 1]
          rememberStored [5, 4] [] @?= [5, 4]
          rememberStored [5, 4] [3, 2, 1] @?= [5, 4, 3, 2, 1]
          rememberStored [1, 9, 1, 3] [3, 2, 1] @?= [1, 9, 3, 2]
      , testCase "200 values, and no more than so many of one call are looked at" $ do
          rememberStored [0xa, 0xb] [1000 .. 1199] @?= [0xa, 0xb] <> [1000 .. 1197]
          rememberStored [1000 .. 1299] [1, 2, 3] @?= [1000 .. 1199]
          -- the cut comes before doubles are taken out
          rememberStored (replicate 199 7 <> [8, 9]) [1, 2] @?= [7, 8, 1, 2]
      ]

  , testGroup "Where a remembered value goes"
      [ testCase "the same places, by the same dice, as in version 5.0" $
          forM_ [ (pool, arguments) | pool <- pools, arguments <- handlers ] $ \(pool, arguments) ->
            forM_ [ (active, seed) | active <- [False, True], seed <- [1 .. 100] ] $ \(active, seed) ->
              -- with the number that is next, so none was drawn more or less
              drawn seed ((,) <$> injected 0.5 active pool arguments <*> getRandom)
                @?= (drawn seed ((,) <$> (txOf <$> version50 0.5 active pool arguments) <*> getRandom) :: (Tx, Int))
      , testCase "one number with room for it, before any array" $
          forM_ [1 .. 50] $ \seed -> do
            let goes pool arguments wanted = drawn seed (injected always False pool arguments) @?= txOf wanted
            goes [42] [uint 256 0] [uint 256 42]
            goes [300] [uint 8 1, uint 256 2, AbiBool True] [uint 8 1, uint 256 300, AbiBool True]
            goes [42] [uint 256 0, fixed [1, 2]] [uint 256 42, fixed [1, 2]]
            goes [42] [AbiBool True, fixed [1]] [AbiBool True, fixed [42]]
      , testCase "no struct, no array with a length of its own or of more than 8, and nothing without room" $
          forM_ [1 .. 50] $ \seed ->
            forM_ [[tuple [uint 256 1]], [dynamic [1, 2]], [fixed [1 .. 9]], [uint 8 1], [AbiBool True], []] $ \arguments ->
              drawn seed (injected always False [300] arguments) @?= txOf arguments
      , testCase "nothing when nothing is remembered or the kind does without" $
          forM_ [1 .. 50] $ \seed -> do
            drawn seed (injected always True [] [uint 256 1]) @?= txOf [uint 256 1]
            drawn seed (injected 0 True [42] [uint 256 1]) @?= txOf [uint 256 1]
      ]

  , testGroup "Shrinking"
      [ testCase "each element of an array of a fixed length by its own coin" $ do
          let shrunk = [ V.toList vs | AbiArray _ _ vs <- many 1000 $ shrinkAbiValue $ fixed [big, big] ]
          length shrunk @?= 1000
          length (filter staysAlone shrunk) `isBetween` (200, 300)
          length (filter (== [uint 256 big, uint 256 big]) shrunk) `isBetween` (200, 300)
      , testCase "and of one without" $ do
          let shrunk = [ V.toList vs | AbiArrayDynamic _ vs <- many 4000 $ shrinkAbiValue $ dynamic [big, big] ]
          length shrunk @?= 4000
          -- in one of ten tries elements change, in the others they go
          length (filter staysAlone shrunk) `isBetween` (60, 140)
      ]
  ]
  where
  big = 10 ^ (30 :: Int) :: Integer
  staysAlone = \case
    [a, b] -> a == uint 256 big && b /= a
    _ -> False

-- | More than any number that 'getRandom' gives, so every new call gets a value.
always :: Double
always = 2

drawn :: Int -> Rand StdGen a -> a
drawn seed action = evalRand action (mkStdGen seed)

many :: Int -> Rand StdGen a -> [a]
many n = drawn 1 . replicateM n

isBetween :: Int -> (Int, Int) -> IO ()
isBetween n (low, high) = assertBool (show n <> " is not between " <> show low <> " and " <> show high) $ n >= low && n <= high

uint :: Int -> Integer -> AbiValue
uint size = AbiUInt size . fromInteger

fixed, dynamic :: [Integer] -> AbiValue
fixed ns = AbiArray (length ns) (AbiUIntType 256) $ V.fromList $ uint 256 <$> ns
dynamic ns = AbiArrayDynamic (AbiUIntType 256) $ V.fromList $ uint 256 <$> ns

tuple :: [AbiValue] -> AbiValue
tuple = AbiTuple . V.fromList

txOf :: [AbiValue] -> Tx
txOf arguments = basicTx "f" arguments 0x10000 0x20000 1000000 (0, 0)

-- | A new call of a worker with this share of 'storedShare', with and without
-- @activeContracts@, that remembers these values.
injected :: Double -> Bool -> [W256] -> [AbiValue] -> Rand StdGen Tx
injected storedShare activeContracts storedValues arguments = evalStateT (withStoredValue $ txOf arguments) worker
  where
  worker = initialWorkerState { rules, genDict, storedValues } :: WorkerState
  rules = (rulesOf EchidnaDeep) { storedShare } :: Rules
  genDict = emptyDict { activeContracts } :: GenDict

-- | Around the 50 values that are drawn more often, and around the limit
pools :: [[W256]]
pools = [[], [7], [300, 7], take 50 mixed, take 51 mixed, take 200 mixed]
  where mixed = [ if even n then n else 2 ^ (200 :: Int) + n | n <- [1 .. 200] ]

handlers :: [[AbiValue]]
handlers =
  [ [], [uint 256 1], [uint 8 1], [uint 8 1, uint 128 2, uint 256 3], [AbiBool True, uint 256 1]
  , [uint 256 1, fixed [1, 2]], [uint 8 1, fixed [1, 2]], [fixed [1, 2], fixed [1, 2, 3]], [fixed [1 .. 9]]
  , [tuple [uint 256 1, uint 256 2]], [dynamic [1, 2]], [uint 256 1, tuple [uint 256 2], dynamic [3]]
  ]

-- | What 'withStoredValue' did with the arguments of a new call in version 5.0, kept here to
-- compare with. Do not change it.
version50 :: MonadRandom m => Double -> Bool -> [W256] -> [AbiValue] -> m [AbiValue]
version50 share activeOn values arguments
  | not (share > 0) || null values = pure arguments
  | otherwise = do
      now <- (< share) <$> getRandom
      if not now then pure arguments else do
        let n = length values
        poolLen <- if n > 50 then (\recent -> if recent then 50 else n) <$> getRandom else pure n
        v1 <- (values !!) <$> getRandomR (0, poolLen - 1)
        value <- if activeOn && poolLen >= 2
          then getRandomR (0 :: Int, 9) >>= \case
            0 -> do
              v2 <- (values !!) <$> getRandomR (0, poolLen - 1)
              let tot = toInteger v1 + toInteger v2
              pure $ if tot < 2 ^ (256 :: Int) then fromInteger tot else v1
            1 -> do
              v2 <- (values !!) <$> getRandomR (0, poolLen - 1)
              pure $ if v1 >= v2 then v1 - v2 else v2 - v1
            _ -> pure v1
          else pure v1
        let places = [ (place, size) | (place, AbiUInt size _) <- zip [0 ..] arguments, size == 256 || value < 2 ^ size ]
        if not (null places) then do
          (place, size) <- (places !!) <$> getRandomR (0, length places - 1)
          pure [ if at == place then AbiUInt size (fromIntegral value) else argument | (at, argument) <- zip [0 :: Int ..] arguments ]
        else do
          let arrPlaces =
                [ (place, idx, size)
                | (place, AbiArray len _ vs) <- zip [0 ..] arguments
                , len <= 8
                , (idx, AbiUInt size _) <- zip [0 ..] (V.toList vs)
                , size == 256 || value < 2 ^ size
                ]
          if null arrPlaces then pure arguments else do
            (place, idx, size) <- (arrPlaces !!) <$> getRandomR (0, length arrPlaces - 1)
            let upd (at, AbiArray len ty vs) | at == place =
                  AbiArray len ty (vs V.// [(idx, AbiUInt size (fromIntegral value))])
                upd (_, arg) = arg
            pure $ map upd (zip [0 :: Int ..] arguments)
