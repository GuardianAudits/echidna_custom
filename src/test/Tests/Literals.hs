module Tests.Literals (literalTests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import Data.Aeson (Value(..))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Text.Encoding (encodeUtf8)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import EVM.Solidity (BuildOutput(..), SourceCache(..))

import Common (overrideQuiet)
import Echidna.Config (defaultConfig)
import Echidna.Solidity.Foundry (ProjectFolders(..), projectFolders)
import Echidna.SourceAnalysis.Literals (Literals(..), ProjectCode(..), literalsIn, literalsOf, enumsOf, projectCode)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Config (EConfig(..))

literalTests :: TestTree
literalTests = testGroup "Literals of the source"
  [ testCase "numbers" $ do
      numbersIn "1_000 0xff 0xFF_ff 1e18 1.5e3 .5e1 2e-1 25e-1 007" @?= [0, 2, 5, 7, 255, 1000, 1500, 65535, 10 ^ (18 :: Int)]
      -- a unit can be in the next line; a year has 365 days
      numbersIn "1 days 0.5 ether 2 gwei 3\n weeks 1 years 1 szabo 1 finney 7 wei" @?=
        [7, 86400, 1814400, 31536000, 2 * 10 ^ (9 :: Int), 10 ^ (12 :: Int), 10 ^ (15 :: Int), 5 * 10 ^ (17 :: Int)]
      -- the minus is not part of the literal
      numbersIn "x = -5; y = 4-3; z = a-6" @?= [3, 4, 5, 6]
      numbersIn "uint256 x1; bytes32 _9; $8 = a[1:2]; b.c(10).d" @?= [1, 2, 10]
      -- more than the compiler takes
      numbersIn "1e999999999999 3" @?= [3]
  , testCase "strings" $ do
      stringsIn "\"a\", 'b\"c', \"d\\\"e\", 'f\\'', \"\"" @?= ["", "a", "b\"c", "d\"e", "f'"]
      stringsIn "\"one \" \n 'and two'" @?= ["one and two"]
      stringsIn "'\\x41\\u0042\\n\\\\'" @?= ["AB\n\\"]
      -- bytes, in solc's tree a kind of their own, and no text
      stringsIn "hex\"12\" hex'34' unicode\"x\" '\\xff'" @?= []
  , testCase "what is no literal" $ do
      numbersIn "// 1\n/* 2 \" */ 3 /** 4 */ // 5 '\r 6" @?= [3, 6]
      literalsOf "\"// no comment\", 'nor /* this', 7" @?= Literals (Set.fromList [7]) (Set.fromList ["// no comment", "nor /* this"])
      literalsOf "pragma solidity ^0.8.1; import {A} from \"./A1.sol\"; 8" @?= Literals (Set.fromList [8]) mempty
      literalsOf "assembly (\"memory-safe\") { if 9 { mstore(10, \"}\") } } 11" @?= Literals (Set.fromList [11]) mempty
      -- cut off in the middle
      mapM_ (\source -> literalsOf source @?= mempty) ["", "/* 1", "assembly { 1", "pragma 1", "/"]
  , testCase "enums and how many values they have" $
      enumsOf (BS8.unlines
        [ "import { A } from './A.sol'; enum Size { Small, /* no */ Large } // enum No { A }"
        , "struct S { Size size; } abstract contract Vault is Base(1), IVault { function f() external { if (a) { b; } }"
        , "enum Kind { Open } string s = 'enum No { A }'; } function free() pure { } enum Last { A1, _b, c } interface I { enum Kind { A, B } }" ])
      @?= [("Size", 2), ("Vault.Kind", 1), ("Last", 3), ("I.Kind", 2)]
  , testCase "the code of the project" $ do
      let folders = ProjectFolders { profile = "fuzzing", out = "out", src = "fuzzing", test = "./lib/fuzzing/" }
          cache = SourceCache { files = Map.fromList $ zip [0 ..] $ zip paths [ BS8.pack (show n) | n <- [1 :: Int ..] ], asts = mempty }
          paths = [ "/home/p/contracts/Vault.sol", "fuzzing/Fuzz.sol", "lib/fuzzing/Test.sol", "/home/p/lib/forge-std/Test.sol"
                  , "fuzzing2/Fuzz.sol", "script/Deploy.sol", "/home/shared/A.sol", "fuzzing/Old.vy" ]
          found = foundFor "fuzzing/Fuzz.sol"
          foundFor tested more known = let code = projectCode more tested "/home/p" known cache in (Set.toList code.literals.numbers, code.files, code.leftOut)
      found [] (Just folders) @?=
        ([2, 3], 2, ["contracts/Vault.sol", "lib/forge-std/Test.sol", "fuzzing2/Fuzz.sol", "script/Deploy.sol", "/home/shared/A.sol"])
      found ["contracts", "../shared"] (Just folders) @?= ([1, 2, 3, 7], 4, ["lib/forge-std/Test.sol", "fuzzing2/Fuzz.sol", "script/Deploy.sol"])
      -- a tested contract outside of these folders brings its own, but never the whole project
      foundFor "/home/p/fuzzing2/Fuzz.sol" [] (Just folders) @?=
        ([2, 3, 5], 3, ["contracts/Vault.sol", "lib/forge-std/Test.sol", "script/Deploy.sol", "/home/shared/A.sol"])
      projectCode [] "Fuzz.sol" "/home/p" (Just folders) cache @?=
        (projectCode [] "fuzzing/Fuzz.sol" "/home/p" (Just folders) cache) { from = "profile fuzzing, folders fuzzing and ./lib/fuzzing/, Fuzz.sol of the tested contract" }
      -- without a foundry.toml
      found [] Nothing @?= ([1, 2, 5, 7], 4, ["lib/fuzzing/Test.sol", "lib/forge-std/Test.sol", "script/Deploy.sol"])
      found ["lib/fuzzing"] Nothing @?= ([1, 2, 3, 5, 7], 5, ["lib/forge-std/Test.sol", "script/Deploy.sol"])
  , testCase "a copy of a project brings the folders that forge named" $
      withSystemTempDirectory "folders" $ \dir -> do
        writeFile (dir </> ".foundry-folders.json") "{\"profile\":\"ci\",\"out\":\"build\",\"src\":\"contracts\",\"test\":\"fuzzing\"}"
        projectFolders dir >>= (@?= Nothing)
        writeFile (dir </> "foundry.toml") "[profile.default]"
        projectFolders dir >>= (@?= Just ProjectFolders { profile = "ci", out = "build", src = "contracts", test = "fuzzing" })
  , testCase "the same as in the tree of solc" $ do
      let conf = overrideQuiet defaultConfig
      build <- compileContracts conf.solConf ("cores/Literals.sol" :| [])
      let tree = foldMap inTree build.sources.asts
      literalsIn build.sources @?= tree
      assertBool "too few to compare" $ Set.size tree.numbers > 10 && Set.size tree.strings >= 3
  ]
  where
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
    _ -> mempty
  unit node = case KeyMap.lookup "subdenomination" node of
    Just (String name) -> BS8.cons ' ' (encodeUtf8 name) :: ByteString
    _ -> ""
