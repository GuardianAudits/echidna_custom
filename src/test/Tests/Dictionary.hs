module Tests.Dictionary (dictionaryTests) where

import Control.Monad (replicateM)
import Control.Monad.Random.Strict (evalRand, mkStdGen)
import Data.List (foldl')
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import EVM.ABI (AbiType(..), AbiValue(..), abiValueType)
import EVM.Types (keccak')

import Echidna.ABI

dictionaryTests :: TestTree
dictionaryTests = testGroup "Dictionary"
  [ testCase "learns only what an argument or a number can use" $ do
      let dict = learn (AbiTuple mempty) $ learn (AbiBool True) $ learn (AbiUInt 8 7) $ learn (AbiAddress 5) start
      Map.keysSet dict.constants @?= Set.fromList [AbiUIntType 256, AbiUIntType 8, AbiAddressType]
      dict.dictValues @?= Set.fromList [1, 7]
  , testCase "bytes can be a callback, whose arguments are needed too" $
      neededTypes [("back", [AbiArrayDynamicType AbiBoolType])] [("f", [AbiBytesDynamicType])]
        @?= Set.fromList [AbiBytesDynamicType, AbiArrayDynamicType AbiBoolType, AbiBoolType]
  , testCase "forgets old numbers, never those of the source" $ do
      let amount = 3 * maxRecent
          dict = foldl' (flip $ learn . AbiUInt 256 . fromIntegral) start [10 .. amount]
          known = Map.findWithDefault mempty (AbiUIntType 256) dict.constants
      assertBool "source" $ AbiUInt 256 1 `Set.member` known && 1 `Set.member` dict.dictValues
      assertBool "newest" $ all (\n -> AbiUInt 256 (fromIntegral n) `Set.member` known) [amount - maxRecent + 1 .. amount]
      assertBool "oldest" $ AbiUInt 256 10 `Set.notMember` known
      assertBool "size" $ Set.size known <= 2 * maxRecent + 2 && Set.size dict.dictValues <= 2 * maxRecent + 2
  , testCase "smallSteps: every second changed number moves by a little" $ do
      let x = 5 * 10 ^ (20 :: Int) :: Integer
          changes smallSteps = evalRand (replicateM 10000 $ mutateAbiValue smallSteps $ AbiUInt 256 $ fromInteger x) (mkStdGen 7)
          distances values = [ abs (toInteger n - x) | AbiUInt _ n <- values, toInteger n /= x ]
          little values = length $ filter (<= 2 ^ (32 :: Int)) $ distances values
      -- without it the same numbers as before there was a switch
      keccak' (encodeUtf8 $ T.pack $ show $ changes False) @?= 0x3bc8e7b8d0f8e81126af2203403d449cb0c32f8bf8936a0cf0f8ce5d9f5d4f2a
      little (changes False) @?= 0
      let changed = length $ distances $ changes True
      assertBool (show changed) $ changed > 900 && changed < 1100
      assertBool (show $ little $ changes True) $ abs (2 * little (changes True) - changed) < 120
  ]
  where
    start = mkGenDict 0.4 (Set.singleton $ AbiUInt 256 1) mempty 0 (const Nothing) [] [("f", [AbiUIntType 256, AbiAddressType])]
    learn v = learnValues (Map.singleton (abiValueType v) (Set.singleton v))
