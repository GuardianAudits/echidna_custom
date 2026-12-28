module Tests.Literals (literalTests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Control.Monad (forM_)
import Data.Aeson (Value(..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Char8 qualified as BS8
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text.Encoding (encodeUtf8)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import EVM.Solidity (BuildOutput(..), SourceCache(..))
import EVM.Types (keccak')

import Common (overrideQuiet)
import Echidna.Config (defaultConfig)
import Echidna.Solidity.Foundry (ProjectFolders(..), projectFolders)
import Echidna.SourceAnalysis.Literals (Literals(..), ProjectCode(..), literalsIn, literalsOf, enumsOf, projectCode, readProjectCode)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Config (EConfig(..))

literalTests :: TestTree
literalTests = testGroup "Literals of the source"
  [ testCase "numbers" $ do
      numbersIn "1_000 0xff 0xFF_ff 1e18 1.5e3 .5e1 2e-1 25e-1 007" @?= [5, 7, 255, 1000, 1500, 65535, 10 ^ (18 :: Int)]
      -- a unit can be in the next line; a year has 365 days
      numbersIn "1 days 0.5 ether 2 gwei 3\n weeks 1 years 1 szabo 1 finney 7 wei" @?=
        [7, 86400, 1814400, 31536000, 2 * 10 ^ (9 :: Int), 10 ^ (12 :: Int), 10 ^ (15 :: Int), 5 * 10 ^ (17 :: Int)]
      -- the minus is not part of the literal
      numbersIn "x = -5; y = 4-3; z = a-6" @?= [3, 4, 5, 6]
      numbersIn "uint256 x1; bytes32 _9; $8 = a[1:2]; b.c(10).d" @?= [1, 2, 10]
      -- more than the compiler takes
      numbersIn "1e999999999999 3" @?= [3]
      numbersIn ("0x" <> BS8.replicate 64 'f' <> " 0x1" <> BS8.replicate 64 '0') @?= [2 ^ (256 :: Int) - 1]
      -- 40 digits are an address
      numbersIn ("0x" <> BS8.replicate 40 '1' <> " 0x" <> BS8.replicate 39 '1') @?= [0x111111111111111111111111111111111111111]
  , testCase "strings" $ do
      stringsIn "\"a\", 'b\"c', \"d\\\"e\", 'f\\'', \"\"" @?= ["", "a", "b\"c", "d\"e", "f'"]
      stringsIn "\"one \" \n 'and two'" @?= ["one and two"]
      stringsIn "'\\x41\\u0042\\n\\\\'" @?= ["AB\n\\"]
      stringsIn "unicode\"x\" unicode'y' f('\\xff')" @?= ["xy", "\255"]
      let bytes = literalsOf "hex\"12_34\" hex'5a'; hex''"
      (Set.toList bytes.byteStrings, bytes.strings) @?= (["", "\x12\x34\x5a"], mempty)
  , testCase "what is no literal" $ do
      numbersIn "// 1\n/* 2 \" */ 3 /** 4 */ // 5 '\r 6" @?= [3, 6]
      literalsOf "\"// no comment\", 'nor /* this', 7" @?= mempty { numbers = Set.fromList [7], strings = Set.fromList ["// no comment", "nor /* this"] }
      literalsOf "pragma solidity ^0.8.1; import {A} from \"./A1.sol\"; 8" @?= mempty { numbers = Set.fromList [8] }
      literalsOf "assembly (\"memory-safe\") { if 9 { mstore(10, \"}\") } } 11" @?= mempty { numbers = Set.fromList [11] }
      -- cut off in the middle
      mapM_ (\source -> literalsOf source @?= mempty) ["", "/* 1", "assembly { 1", "pragma 1", "/"]
  , testCase "constants with a type" $ do
      let top = 2 ^ (256 :: Int)
          padded n = n * 2 ^ (224 :: Int)
      "type(uint24).max, type(int8).min; type(int).max; type(uint).min" `gives`
        [("int256", top `div` 2 - 1), ("int8", top - 128), ("uint24", 2 ^ (24 :: Int) - 1), ("uint256", 0)]
      -- no more than what it is
      "type(uint7).max; type(C).max; type(uint8).name; my.type(uint8).max; uint8.max" `gives` []
      -- every part of an expression counts, but not a number that stands alone
      "x = 2 ** 32 - 1; y = (5);" `gives` [("uint256", 2 ^ (32 :: Int) - 1), ("uint256", 2 ^ (32 :: Int))]
      "2 * 2 ether" `gives` [("uint256", 4 * 10 ^ (18 :: Int))]
      "uint(-2)" `gives` [("int256", top - 2), ("uint256", top - 2)]
      "address(0x11); address(0) == a; address(this); payable(address(uint160(7)))" `gives` [("address", 0), ("address", 7), ("address", 0x11), ("uint160", 7)]
      ("f(0x" <> BS8.replicate 40 'a' <> ")") `gives` [("address", 0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa)]
      "bytes4(0x12345678); bytes4(uint32(0x12345678)); bytes2(bytes4(0x12345678)); bytes4(bytes2(0x1234))" `gives`
        [("bytes2", padded 0x12340000), ("bytes4", padded 0x12340000), ("bytes4", padded 0x12345678), ("uint32", 0x12345678)]
      -- the slot of EIP-1967
      let hash = toInteger $ keccak' "eip1967.proxy.implementation"
      "bytes32(uint256(keccak256('eip1967.proxy.implementation')) - 1)" `gives`
        [("bytes32", hash), ("bytes32", hash - 1), ("uint256", hash), ("uint256", hash - 1)]
  , testCase "constants of a type stay in it, as in Foundry" $ do
      let top = 2 ^ (256 :: Int)
          -- the value of the whole expression, if it has one
          worth source value = assertBool (show source <> " is not " <> show value) $ value `elem` constantsOf source
          nothing source parts = source `gives` parts
      worth "uint8(-2)" ("uint8", 254)
      worth "uint8(257)" ("uint8", 1)
      worth "int8(255)" ("int8", top - 1)
      worth "int256(1) - 2" ("int256", top - 1)
      worth "~int256(0)" ("int256", top - 1)
      worth "int16(int8(-1))" ("int16", top - 1)
      worth "int16(uint8(255))" ("int16", 255)
      worth "uint16(int8(-1))" ("uint16", 65535)
      worth "-2 ** 255" ("int256", top `div` 2)
      worth "2 ** 3 ** 2" ("uint256", 512)
      worth "7 - 4 - 2" ("uint256", 1)
      worth "1 | 6 & 3 ^ 8" ("uint256", 11)
      worth "3 - 5" ("uint256", top - 2)
      worth "-7 / 2" ("int256", top - 3)
      worth "-7 % 4" ("int256", top - 3)
      "~uint8(0)" `gives` [("uint8", 0), ("uint8", 255)]
      worth "uint8(1) << 8" ("uint8", 0)
      worth "int8(1) << 7" ("int8", top - 128)
      worth "uint8(255) << 256" ("uint8", 0)
      worth "uint8(250) + 5" ("uint8", 255)
      worth "uint8(10) ** uint256(2)" ("uint8", 100)
      worth "uint8(0x80) >> uint256(0)" ("uint8", 128)
      worth "uint8(1) + uint16(2)" ("uint16", 3)
      worth "int8(5) ** 3" ("int8", 125)
      worth "(-1) ** 301" ("int256", top - 1)
      -- these would revert
      "uint8(250) + 10" `nothing` [("uint8", 250)]
      "uint8(1) - 2" `nothing` [("uint8", 1)]
      "uint8(10) ** 3" `nothing` [("uint8", 10)]
      "int8(64) * 2" `nothing` [("int8", 64)]
      mapM_ (`nothing` []) ["2 ** 256", "2 ** 999999999999999999", "1 / 0", "1 % 0", "2 ** x", "K - 1", "1 < 2", "1 == 1", "!1"]
      "-type(int8).min" `nothing` [("int8", top - 128)]
  , testCase "constants in the middle of code" $ do
      let minus n = ("int256", 2 ^ (256 :: Int) - n)
          power n = ("uint256", 2 ^ (n :: Int))
      "function f(uint256 a, uint8[2 ** 3] memory b) external returns (uint8) { return -1; }" `gives` [minus 1, power 3]
      "if (a) return -1; else return -2; for (uint i = 0; i < 2 ** 5; i++) { i--; --i; a - -3; } a[i--] = 1; b = i-- - 1;" `gives`
        [minus 3, minus 2, minus 1, power 5]
      -- a + 2 ** 3 - 1 has the sum on the left, and that is not known
      "a + 2 ** 3 - 1; a - (2 ** 4 - 0); x ? -1 : 2 ** 6; c = -a * 2 ** 7" `gives` [minus 1, power 3, power 4, power 6, power 7]
      "a.f{value: 2 ** 9, gas: 1}(-5).g(-6); S({a: 2 ** 4, b: -7}); [2 ** 5, -8]; m[-9] = 3; (, x) = (1, -10); return (1, 2);" `gives`
        ([ minus n | n <- [5 .. 10] ] <> [power 9, power 4, power 5])
      "contract A is B(2 ** 3) { mapping(uint256 => uint8) m; uint8 constant K = 2 ** 4; using {add as +, sub as -} for T; }" `gives` [power 3, power 4]
      -- cut off in the middle
      mapM_ (`gives` []) ["(", "f(", "-", "1 +", "a[", "f{a:", "type(", "type(uint8", "address(", ")", "}", "a ? "]
  , testCase "enums and how many values they have" $
      enumsOf (BS8.unlines
        [ "import { A } from './A.sol'; enum Size { Small, /* no */ Large } // enum No { A }"
        , "struct S { Size size; } abstract contract Vault is Base(1), IVault { function f() external { if (a) { b; } }"
        , "enum Kind { Open } string s = 'enum No { A }'; } function free() pure { } enum Last { A1, _b, c } interface I { enum Kind { A, B } }" ])
      @?= [("Size", 2), ("Vault.Kind", 1), ("Last", 3), ("I.Kind", 2)]
  , testCase "the code of the project" $ do
      let folders = ProjectFolders { profile = "fuzzing", out = "out", src = "fuzzing", test = "./lib/fuzzing/", remappings = [] }
          cache = SourceCache { files = Map.fromList $ zip [0 ..] $ zip paths [ BS8.pack (show n) | n <- [1 :: Int ..] ], asts = mempty }
          paths = [ "/home/p/contracts/Vault.sol", "fuzzing/Fuzz.sol", "lib/fuzzing/Test.sol", "/home/p/lib/forge-std/Test.sol"
                  , "fuzzing2/Fuzz.sol", "script/Deploy.sol", "/home/shared/A.sol", "fuzzing/Old.vy" ]
          found = foundFor "fuzzing/Fuzz.sol"
          foundFor tested more known = let code = projectCode more tested "/home/p" known ["lib/fuzzing/Test.sol"] cache in (Set.toList code.literals.numbers, code.files, code.leftOut)
      found [] (Just folders) @?=
        ([2, 3], 2, ["contracts/Vault.sol", "lib/forge-std/Test.sol", "fuzzing2/Fuzz.sol", "script/Deploy.sol", "/home/shared/A.sol"])
      found ["contracts", "../shared"] (Just folders) @?= ([1, 2, 3, 7], 4, ["lib/forge-std/Test.sol", "fuzzing2/Fuzz.sol", "script/Deploy.sol"])
      -- a tested contract outside of these folders brings its own, but never the whole project
      foundFor "/home/p/fuzzing2/Fuzz.sol" [] (Just folders) @?=
        ([2, 3, 5], 3, ["contracts/Vault.sol", "lib/forge-std/Test.sol", "script/Deploy.sol", "/home/shared/A.sol"])
      projectCode [] "Fuzz.sol" "/home/p" (Just folders) [] cache @?=
        (projectCode [] "fuzzing/Fuzz.sol" "/home/p" (Just folders) [] cache) { from = "profile fuzzing, folders fuzzing and ./lib/fuzzing/, Fuzz.sol of the tested contract" }
      -- without a foundry.toml
      found [] Nothing @?= ([1, 2, 5, 7], 4, ["lib/fuzzing/Test.sol", "lib/forge-std/Test.sol", "script/Deploy.sol"])
      found ["lib/fuzzing"] Nothing @?= ([1, 2, 3, 5, 7], 5, ["lib/forge-std/Test.sol", "script/Deploy.sol"])
  , testCase "tests that forge would not compile bring no numbers" $ do
      let folders = ProjectFolders { profile = "default", out = "out", src = "src", test = "test", remappings = ["t/=lib/t/", "lib/x:t/base/=test/"] }
          files =
            [ ("src/Vault.sol", "1"), ("src/Old.t.sol", "2")
            , ("test/Fuzz.sol", "import {A} from './setup/../Setup.t.sol'; import * as B from \"t/base/Base.sol\"; 3")
            , ("test/Setup.t.sol", "import 'test/Deep.t.sol' as D; 4"), ("test/Base.sol", "5"), ("test/Deep.t.sol", "import './Fuzz.sol'; 6")
            , ("test/Unit.t.sol", "import './OnlyHere.t.sol'; 7"), ("test/OnlyHere.t.sol", "8"), ("test/Other.sol", "9")
            , ("test/Mock.sol", "10"), ("test/Mock.t.sol", "11"), ("lib/t/base/Base.sol", "12") ]
          noTests = ["src/Vault.sol", "/home/p/test/Mock.sol", "test/Mock.t.sol", "test/OnlyHere.t.sol"]
          code = projectCode [] "test/Fuzz.sol" "/home/p" (Just folders) noTests SourceCache { files = Map.fromList (zip [0 ..] files), asts = mempty }
      Set.toList code.literals.numbers @?= [1, 2, 3, 4, 5, 6, 10]
      code.leftOut @?= ["test/Unit.t.sol", "test/OnlyHere.t.sol", "test/Other.sol", "test/Mock.t.sol", "lib/t/base/Base.sol"]
  , testCase "files that a build of the tested contract alone left out" $
      withSystemTempDirectory "files" $ \dir -> do
        writeFile (dir </> "foundry.toml") "[profile.default]"
        writeFile (dir </> ".foundry-folders.json") "{\"profile\":\"default\",\"out\":\"out\",\"src\":\"src\",\"test\":\"test\"}"
        forM_ [ ("src", "Unused.sol", "contract Unused { uint a = 1; }")
              , ("test/mocks", "Schemas.sol", "library Schemas { string constant s = 'Pay(uint256 amount)'; uint constant a = 2; }")
              , ("test", "Unit.sol", "import './Helper.t.sol'; contract Unit { function testIt() public { f(3); } }")
              , ("test", "Unit.t.sol", "contract Helper { uint a = 4; }"), ("lib/mocks", "Mock.sol", "contract Mock { uint a = 5; }") ] $ \(folder, file, source) -> do
          createDirectoryIfMissing True (dir </> folder)
          writeFile (dir </> folder </> file) source
        code <- readProjectCode [] "test/Fuzz.sol" dir [] SourceCache { files = Map.fromList [(0, ("test/Fuzz.sol", "6"))], asts = mempty }
        (Set.toList code.literals.numbers, Set.toList code.literals.strings, code.files) @?= ([1, 2, 6], ["Pay(uint256 amount)"], 3)
  , testCase "a copy of a project brings the folders that forge named" $
      withSystemTempDirectory "folders" $ \dir -> do
        writeFile (dir </> ".foundry-folders.json") "{\"profile\":\"ci\",\"out\":\"build\",\"src\":\"contracts\",\"test\":\"fuzzing\"}"
        projectFolders dir >>= (@?= Nothing)
        writeFile (dir </> "foundry.toml") "[profile.default]"
        projectFolders dir >>= (@?= Just ProjectFolders { profile = "ci", out = "build", src = "contracts", test = "fuzzing", remappings = [] })
  , testCase "the same as in the tree of solc" $ do
      let conf = overrideQuiet defaultConfig
      build <- compileContracts conf.solConf ("cores/Literals.sol" :| [])
      let tree = foldMap inTree build.sources.asts
          ours = literalsIn build.sources
      (ours.numbers, ours.strings, ours.byteStrings) @?= (tree.numbers, tree.strings, tree.byteStrings)
      -- the address of the contract is one in the tree because it is no number
      assertBool "the address" $ ("address", 0xdeadbeef) `Set.member` ours.constants
      assertBool "the greatest uint8" $ ("uint8", 255) `Set.member` ours.constants
      assertBool "too few to compare" $ Set.size tree.numbers > 10 && Set.size tree.strings >= 3
  ]
  where
  gives source expected = constantsOf source @?= sort expected
  constantsOf = Set.toList . (.constants) . literalsOf
  numbersIn = Set.toList . (.numbers) . literalsOf
  stringsIn = Set.toList . (.strings) . literalsOf

-- | The nodes of a syntax tree that are a number or a string.
inTree :: Value -> Literals
inTree = \case
  Object node -> literal node <> foldMap inTree node
  Array nodes -> foldMap inTree nodes
  _ -> mempty
  where
  literal node = case (KeyMap.lookup "nodeType" node, KeyMap.lookup "kind" node, KeyMap.lookup "value" node) of
    (Just "Literal", Just "number", Just (String value)) -> literalsOf $ encodeUtf8 value <> unit node
    (Just "Literal", Just "string", Just (String value)) -> mempty { strings = Set.singleton $ encodeUtf8 value }
    (Just "Literal", Just "unicodeString", Just (String value)) -> mempty { strings = Set.singleton $ encodeUtf8 value }
    (Just "Literal", Just "hexString", _) | Just (String value) <- KeyMap.lookup "hexValue" node ->
      mempty { byteStrings = Set.singleton $ either error id $ BS16.decode $ encodeUtf8 value }
    _ -> mempty
  unit node = case KeyMap.lookup "subdenomination" node of
    Just (String name) -> BS8.cons ' ' (encodeUtf8 name) :: ByteString
    _ -> ""
