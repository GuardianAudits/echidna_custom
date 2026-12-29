module Tests.Encoding (encodingJSONTests) where

import Control.Monad (zipWithM)
import Data.Aeson (encode, decode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (pack)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import System.Directory (createDirectory, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem.StableName (makeStableName)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit ((@?=), assertBool, testCase)
import Test.Tasty.QuickCheck (Arbitrary(..), Gen, (===), chooseInt, chooseInteger, conjoin, oneof, property, testProperty, resize)

import EVM.ABI (AbiType(..), AbiValue(..), abiValueType, decodeAbiValue, encodeAbiValue)
import EVM.Solidity (SourceCache(..))
import EVM.Types (Addr, W256)

import Echidna.ABI (abiCalldata, calldataLengthOf)
import Echidna.Execution (shareCalls)
import Echidna.Foundry (decodeExact)
import Echidna.Output.Corpus (findTxs, loadTxs)
import Echidna.Output.Source (CoverageSnapshot(..), coverageLineHits, ppCoveredCode)
import Echidna.Types.Coverage (CoverageFileType(..))
import Echidna.Types.Tx (TxCall(..), Tx(..), basicTx)

instance Arbitrary Addr where
  arbitrary = fromInteger <$> arbitrary

instance Arbitrary W256 where
  arbitrary = fromInteger <$> arbitrary

-- | A number of 256 bits: a random one, or one with few or nearly all bits set
newtype Words = Words Integer deriving Show

instance Arbitrary Words where
  arbitrary = Words <$> oneof [chooseInteger (0, top), (2 ^) <$> bits, (\n -> 2 ^ n - 1) <$> bits, (\n -> top - 2 ^ n) <$> bits]
    where
    top = 2 ^ (256 :: Int) - 1
    bits = chooseInt (0, 255)

instance Arbitrary TxCall where
  arbitrary = do
    s <- arbitrary
    cs <- resize 32 arbitrary
    return $ SolCall (pack s, cs)

instance Arbitrary Tx where
  arbitrary = Tx <$> a <*> a <*> a <*> a <*> a <*> a <*> a
    where a :: Arbitrary a => Gen a
          a = arbitrary

encodingJSONTests :: TestTree
encodingJSONTests =
  testGroup "Tx JSON encoding"
    [ testProperty "decode . encode = id" $ property $ do
        t <- arbitrary :: Gen Tx
        return $ decode (encode t) === Just t
    , testProperty "the length of calldata is right without encoding it" $ property $ do
        args <- resize 12 arbitrary
        pure $ calldataLengthOf args === BS.length (abiCalldata "f()" (V.fromList args))
    , testProperty "hevm reads and writes numbers as the ABI has them, whatever the word" $ \(Words w) -> do
        let word = BS.pack [ fromIntegral (w `div` 256 ^ (31 - i)) | i <- [0 .. 31 :: Int] ]
            signed bits n = let m = n `mod` 2 ^ bits in if m >= 2 ^ (bits - 1) then m - 2 ^ bits else m :: Integer
            as type' = decodeAbiValue type' (BL.fromStrict word)
        conjoin $
          [ as (AbiUIntType n) === AbiUInt n (fromInteger w) | n <- [8, 16 .. 256] ]
          <> [ as (AbiIntType n) === AbiInt n (fromInteger $ signed n w) | n <- [8, 16 .. 256] ]
          <> [ as AbiAddressType === AbiAddress (fromInteger $ w `mod` 2 ^ (160 :: Int)), as AbiBoolType === AbiBool (w /= 0)
             , encodeAbiValue (AbiUInt 256 $ fromInteger w) === word, encodeAbiValue (AbiInt 256 $ fromInteger w) === word
             , encodeAbiValue (AbiAddress $ fromInteger w) === BS.replicate 12 0 <> BS.drop 12 word
             , encodeAbiValue (AbiBytes 5 $ BS.take 5 word) === BS.take 5 word <> BS.replicate 27 0
             , as (AbiBytesType 5) === AbiBytes 5 (BS.take 5 word) ]
    , testProperty "arguments that are decoded one by one are the same" $ property $ do
        args <- resize 12 arbitrary
        pure $ decodeExact (abiValueType <$> args) (BS.drop 4 $ abiCalldata "f()" $ V.fromList args) === args
    , testCase "coverage output escapes invalid source bytes" $ do
        let sourceCache = SourceCache
              { files = Map.singleton 0 ("Bad.sol", BS.pack [0x63, 0x6f, 0xfd, 0x0a, 0x6f, 0x6b])
              , lines = mempty
              , asts = mempty
              }
            covMap = Map.singleton (0 :: W256) VU.empty
            snapshot = CoverageSnapshot { merged = covMap, units = mempty, hits = Nothing }
            output = ppCoveredCode Txt sourceCache mempty [] snapshot Nothing "test" []
        assertBool "expected escaped invalid byte in coverage output" ("\\xfd" `T.isInfixOf` output)
        coverageLineHits sourceCache mempty covMap [] [] @?= Map.singleton "Bad.sol" Map.empty
    , testCase "corpus files are read one by one, and others are told apart" $
        withSystemTempDirectory "corpus" $ \dir -> do
          let txs = [basicTx "f" [] 1 2 100 (0, 0)]
          BL.writeFile (dir </> "a.txt") (encode txs)
          BS.writeFile (dir </> "b.txt") "no sequence"
          BL.writeFile (dir </> "c.txt") (encode txs)
          createDirectory (dir </> "folder")
          listed <- findTxs dir
          removeFile (dir </> "c.txt") -- after it was listed
          found <- mapM (\(file, readTxs) -> (file,) <$> readTxs) listed
          sortOn fst found @?= [("a.txt", Just txs), ("b.txt", Nothing), ("c.txt", Nothing)]
          (map fst <$> loadTxs dir) >>= (@?= ["a.txt"])
    , testCase "calls that were replayed before are not kept twice" $ do
        let call n = basicTx "f" [AbiUInt 256 n] 1 2 100 (0, 0)
            asRead ns = fromMaybe [] $ decode $ encode $ call <$> ns
            first = asRead [1, 2]
            again = shareCalls (Map.fromList [ (tx, tx) | tx <- first ]) $ asRead [1, 2, 3]
        again @?= map call [1, 2, 3]
        same <- zipWithM (\a b -> (==) <$> (makeStableName $! a) <*> (makeStableName $! b)) first again
        same @?= [True, True]
    ]
