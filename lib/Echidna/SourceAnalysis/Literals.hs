-- | The numbers and strings that are written in Solidity sources. They are read
-- from the text, because not every compiler puts a syntax tree into its output.
-- They are the literals of the expressions, as in the tree of solc: what is in
-- comments, pragmas, imports and inline assembly does not count.
module Echidna.SourceAnalysis.Literals
  ( Literals(..), literalsIn, literalsOf, enumsOf
  , ProjectCode(..), projectCode, readProjectCode, describeCode
  ) where

import Data.ByteString (ByteString)
import Data.List (intercalate, isPrefixOf, isSuffixOf, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down(..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (makeAbsolute)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, (</>))

import EVM.ABI (AbiType)
import EVM.Solidity (SourceCache(..))

import Echidna.SourceAnalysis.Constants (constantsIn)
import Echidna.SourceAnalysis.Tokens
import Echidna.Solidity.Foundry (ProjectFolders(..), foundryPath, projectFolders)

data Literals = Literals
  { numbers :: Set Integer
    -- ^ With their unit: @1 days@ is 86400. As they are written, so never negative
  , strings :: Set ByteString
    -- ^ What the string is, without quotes and escapes
  , byteStrings :: Set ByteString
    -- ^ @hex"1234"@
  , constants :: Set (Text, Integer)
    -- ^ With a type: addresses, @type(uint8).max@ and what else 'constantsIn' finds
  } deriving (Eq, Show)

instance Semigroup Literals where
  a <> b = Literals (a.numbers <> b.numbers) (a.strings <> b.strings) (a.byteStrings <> b.byteStrings) (a.constants <> b.constants)

instance Monoid Literals where
  mempty = Literals mempty mempty mempty mempty

-- | The literals of all Solidity files of a build.
literalsIn :: SourceCache -> Literals
literalsIn = foldMap (literalsOf . snd) . solidityFiles

solidityFiles :: SourceCache -> [(FilePath, ByteString)]
solidityFiles cache = [ file | file@(path, _) <- foldr (:) [] cache.files, ".sol" `isSuffixOf` path ]

-- | The enums of a source file and how many values each has. One that stands in a
-- contract is @Contract.Kind@.
enumsOf :: ByteString -> [(ByteString, Int)]
enumsOf = outside . tokens
  where
  outside = \case
    Name kind : Name contract : rest | kind `elem` ["contract", "interface", "library"] ->
      inside contract (0 :: Int) $ dropWhile (/= Sign '{') rest
    Name "enum" : Name name : rest -> let (found, after) = members name rest in found : outside after
    _ : rest -> outside rest
    [] -> []
  inside contract depth = \case
    Name "enum" : Name name : rest -> let (found, after) = members (contract <> "." <> name) rest in found : inside contract depth after
    Sign '{' : rest -> inside contract (depth + 1) rest
    Sign '}' : rest -> if depth == 1 then outside rest else inside contract (depth - 1) rest
    _ : rest -> inside contract depth rest
    [] -> []
  members name rest = let (values, after) = break (== Sign '}') rest in ((name, length [ () | Name _ <- values ]), drop 1 after)

-- | The literals of the project itself. Those of libraries like forge-std are
-- many, and hardly one of them means something to the contracts under test.
data ProjectCode = ProjectCode
  { literals :: Literals
  , from :: String
    -- ^ which rule chose the files, for the log
  , files :: Int
  , leftOut :: [FilePath]
    -- ^ relative to the project
  , enums :: Set (ByteString, Int)
    -- ^ of all files, as in Foundry
  , withEnums :: Map Text (Map (Text, [AbiType]) Text)
    -- ^ by the name of the contract, see 'enumFunctions'
  } deriving (Eq, Show)

instance Semigroup ProjectCode where
  a <> b = ProjectCode (a.literals <> b.literals) (a.from <> b.from) (a.files + b.files) (a.leftOut <> b.leftOut)
    (a.enums <> b.enums) (a.withEnums <> b.withEnums)

instance Monoid ProjectCode where
  mempty = ProjectCode mempty mempty 0 mempty mempty mempty

-- | The code of the project at this path. More folders are those of
-- foundryLiteralsFrom in the config, the file is that of the tested contract.
readProjectCode :: [FilePath] -> FilePath -> FilePath -> SourceCache -> IO ProjectCode
readProjectCode more tested root cache = do
  absRoot <- makeAbsolute root
  folders <- projectFolders root
  pure $ projectCode more tested absRoot folders cache

-- | Like Foundry it takes what lies in the folders for sources and tests. See
-- LiteralsCollector::process in crates/evm/fuzz/src/strategies/literals.rs;
-- what the comment there says is not quite what it does. Constants of other
-- contracts are not lost, the core finds them in the bytecode. A contract that
-- forge tests always lies in these folders. Here it can lie elsewhere, and then
-- its folder counts as one for tests.
projectCode :: [FilePath] -> FilePath -> FilePath -> Maybe ProjectFolders -> SourceCache -> ProjectCode
projectCode more tested absRoot known cache = ProjectCode
  { literals = foldMap (literalsOf . snd) own
  , from = rule <> concat [ ", " <> folder <> " of the tested contract" | folder <- ofTested ] <> concatMap (", " <>) more
  , files = length own
  , leftOut = relative . fst <$> others
  , enums = foldMap (Set.fromList . enumsOf . snd) (solidityFiles cache)
  , withEnums = mempty }
  where
  (own, others) = partition (\(path, _) -> isOwn path || path `isIn` (ofTested <> more)) (solidityFiles cache)
  ofTested
    | isOwn tested = []
    -- the whole project would be too much
    | parts (takeDirectory tested) == root = [relative tested]
    | otherwise = [relative $ takeDirectory tested]
  (rule, isOwn) = case known of
    Just folders -> ("profile " <> T.unpack folders.profile <> ", folders " <> folders.src <> " and " <> folders.test, (`isIn` [folders.src, folders.test]))
    Nothing -> ("no foundry.toml that forge can read, all but " <> intercalate ", " libraries, not . (`isIn` libraries))
  libraries = ["lib", "node_modules", "script"]
  isIn path = any $ \folder -> parts folder `isPrefixOf` parts path
  root = parts "."
  parts = splitDirectories . normalise . (absRoot </>) . foundryPath absRoot
  relative path = if root `isPrefixOf` parts path then joinPath $ drop (length root) (parts path) else path

-- | For the log: whoever reads it sees whether the protocol is missing.
describeCode :: ProjectCode -> String
describeCode code = show (Set.size code.literals.numbers) <> " numbers, " <> show (Set.size code.literals.constants)
  <> " constants with a type and " <> show (Set.size code.literals.strings) <> " strings from " <> show code.files <> " files (" <> code.from <> "), left out " <> show (length code.leftOut) <> " files"
  <> concatMap (\(folder, n) -> ", " <> folder <> " " <> show n) (take 3 $ sortOn (Down . snd) $ Map.toList byFolder)
  <> "; " <> show (Set.size code.enums) <> " enums, which " <> show (sum $ Map.size <$> code.withEnums) <> " functions take"
  where
  byFolder = Map.fromListWith (+) [ (folderOf path, 1 :: Int) | path <- code.leftOut ]
  -- lib/forge-std, node_modules/@openzeppelin/contracts
  folderOf path = case init $ splitDirectories path of
    lib : scope@('@' : _) : package : _ -> joinPath [lib, scope, package]
    dirs -> joinPath (take 2 dirs)

-- | The literals of a source file.
literalsOf :: ByteString -> Literals
literalsOf source = found { constants = Set.filter (not . isNumber) $ constantsIn code }
  where
  code = codeOf source
  found = collect code
  isNumber (kind, value) = kind == "uint256" && value `Set.member` found.numbers
  collect = \case
    [] -> mempty
    Number digits : Name name : rest | Just unit <- lookup name units -> number unit digits <> collect rest
    Number digits : rest
      | isAddress digits -> collect rest
      | otherwise -> number 1 digits <> collect rest
    Text a : rest -> mempty { strings = Set.singleton a } <> collect rest
    Hex a : rest -> mempty { byteStrings = Set.singleton a } <> collect rest
    _ : rest -> collect rest
  number unit digits = mempty { numbers = foldMap Set.singleton (wholeNumber unit digits) }
