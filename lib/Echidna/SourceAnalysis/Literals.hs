-- | The numbers and strings that are written in Solidity sources. They are read
-- from the text, because not every compiler puts a syntax tree into its output.
-- They are the literals of the expressions, as in the tree of solc: what is in
-- comments, pragmas, imports and inline assembly does not count.
module Echidna.SourceAnalysis.Literals
  ( Literals(..), literalsIn, literalsOf, dictionaryValues, medusaLiterals, enumsOf
  , ProjectCode(..), projectCode, isTestFunction, readProjectCode, describeCode
  ) where

import Control.Monad (filterM)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.List (foldl', intercalate, isPrefixOf, isSuffixOf, nub, partition, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Ord (Down(..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesDirectoryExist, listDirectory, makeAbsolute, pathIsSymbolicLink)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, (</>))

import EVM.ABI (AbiType, AbiValue(..))
import EVM.Solidity (Method(..), SolcContract(..), SourceCache(..))

import Echidna.ABI (MedusaStart(..), makeArrayAbiValues, makeNumAbiValues)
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

-- | What a worker without a core puts into its dictionary for them. It is what
-- 'Echidna.SourceAnalysis.Slither.enhanceConstants' makes of the constants that
-- Slither finds: numbers of all sizes with their neighbours, strings, addresses.
dictionaryValues :: Literals -> Set AbiValue
dictionaryValues found = Set.fromList $
  concatMap makeNumAbiValues (Set.toList found.numbers)
  <> concatMap makeArrayAbiValues (Set.toList $ found.strings <> found.byteStrings)
  <> concatMap typed (Set.toList found.constants)
  where
  typed (kind, value)
    | kind == "address" = [AbiAddress $ fromInteger value]
    | "uint" `T.isPrefixOf` kind = makeNumAbiValues value
    | "int" `T.isPrefixOf` kind = makeNumAbiValues $ if value < 2 ^ (255 :: Int) then value else value - 2 ^ (256 :: Int)
    | otherwise = []

-- | The literals of the source as Medusa takes them when it has no result of
-- Slither, value_set_from_ast.go:12-55: a number itself, its negation, and the
-- address with its last 160 bits. Two mistakes are not repeated: Medusa's year
-- has 7 * 365 days, and it loses numbers with an underscore.
medusaLiterals :: Literals -> MedusaStart
medusaLiterals literals = MedusaStart
  { integers = found <> Set.map negate found
  , others = Set.map (AbiAddress . fromInteger) found <> Set.map AbiString literals.strings
  }
  where
  -- to Medusa an address is a number like the others
  found = literals.numbers <> Set.fromList [ value | ("address", value) <- Set.toList literals.constants ]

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
readProjectCode :: [FilePath] -> FilePath -> FilePath -> [SolcContract] -> SourceCache -> IO ProjectCode
readProjectCode more tested root contracts cache = do
  absRoot <- makeAbsolute root
  folders <- projectFolders root
  notBuilt <- maybe (pure []) (filesNotIn cache absRoot) folders
  let noTests = [ T.unpack $ T.dropEnd 1 file
                | contract <- contracts, let file = fst $ T.breakOnEnd ":" contract.contractName
                , not $ any (isTestFunction . (.name)) contract.abiMap ]
        <> [ file | (file, source) <- notBuilt, holdsNoTests source ]
      next = maybe 0 ((+ 1) . fst) $ Map.lookupMax cache.files
  pure $ projectCode more tested absRoot folders noTests cache { files = cache.files <> Map.fromList (zip [next ..] notBuilt) }

-- | The Solidity files in the folders for sources and tests that the build left out.
-- A build of the tested contract alone has only what that imports. Forge reads the
-- others too: a library in the test folder that nobody imports can hold constants.
filesNotIn :: SourceCache -> FilePath -> ProjectFolders -> IO [(FilePath, ByteString)]
filesNotIn cache absRoot folders = do
  paths <- concat <$> mapM solidityIn (nub [ folder | folder <- normalise . (absRoot </>) <$> [folders.src, folders.test], not $ isRoot folder ])
  mapM (\path -> (path,) <$> BS.readFile path) $ filter ((`Set.notMember` built) . pathUnder absRoot) $ nub paths
  where
  built = Set.fromList $ pathUnder absRoot . fst <$> solidityFiles cache
  -- the libraries and the output lie there as well
  isRoot folder = pathUnder absRoot folder == pathUnder absRoot "."
  solidityIn path = do
    isFolder <- doesDirectoryExist path
    if not isFolder then pure [ path | ".sol" `isSuffixOf` path ] else do
      inside <- map (path </>) <$> listDirectory path
      -- a link can lead back to where it is
      concat <$> (mapM solidityIn =<< filterM (fmap not . pathIsSymbolicLink) (sort inside))

-- | Whether a contract in this file has no test of its own. What it inherits is not
-- seen: only the compiler knows that.
holdsNoTests :: ByteString -> Bool
holdsNoTests = go . tokens
  where
  go code = case break isContract code of
    (_, _ : rest) -> let (own, others) = break isContract rest in none own || go others
    _ -> False
  isContract = (`elem` map Name ["contract", "interface", "library"])
  none code = and [ not $ isTestFunction $ T.pack $ BS8.unpack name | (Name "function", Name name) <- zip code (drop 1 code) ]

-- | Functions that make a contract a test, by TestFunctionKind::classify in
-- crates/common/src/traits.rs.
isTestFunction :: Text -> Bool
isTestFunction name = any (`T.isPrefixOf` name) ["test", "invariant", "statefulFuzz", "table"]

-- | Like Foundry it takes what lies in the folders for sources and tests. See
-- LiteralsCollector::process in crates/evm/fuzz/src/strategies/literals.rs;
-- what the comment there says is not quite what it does. Constants of other
-- contracts are not lost, the core finds them in the bytecode. A contract that
-- forge tests always lies in these folders. Here it can lie elsewhere, and then
-- its folder counts as one for tests.
--
-- When forge is told which contract to test, it does not compile the other tests,
-- see get_sources_to_compile in crates/forge/src/cmd/test/mod.rs. It takes all
-- sources, the tested contract, files of the test folder that hold a contract
-- without tests, unless their name ends with .t.sol, and what all these import.
projectCode :: [FilePath] -> FilePath -> FilePath -> Maybe ProjectFolders -> [FilePath] -> SourceCache -> ProjectCode
projectCode more tested absRoot known noTests cache = ProjectCode
  { literals = foldMap (literalsOf . snd) own
  , from = rule <> concat [ ", " <> folder <> " of the tested contract" | folder <- ofTested ] <> concatMap (", " <>) more
  , files = length own
  , leftOut = relative . fst <$> others
  , enums = foldMap (Set.fromList . enumsOf . snd) (solidityFiles cache)
  , withEnums = mempty }
  where
  (own, others) = partition (\(path, _) -> Set.member (parts path) compiled) candidates
  candidates = solidityFiles cache
  inFolders = Map.fromList [ (parts path, file) | file@(path, _) <- candidates, isOwn path || path `isIn` (ofTested <> more) ]
  -- what forge starts with, and then what is imported from there
  compiled = case known of
    Just folders -> reach (importsFrom folders) Set.empty $ Map.keys $ Map.filter (startsWith folders . fst) inFolders
    Nothing -> Map.keysSet inFolders
  startsWith folders path = path `isIn` (folders.src : ofTested <> more) || parts path == parts tested
    || not (".t.sol" `isSuffixOf` path) && Set.member (parts path) holdNoTests
  holdNoTests = Set.fromList $ parts <$> noTests
  reach next done = \case
    [] -> done
    file : rest | Set.member file done -> reach next done rest
                | otherwise -> reach next (Set.insert file done) (next file <> rest)
  importsFrom folders file = filter (`Map.member` inFolders)
    [ imported folders (joinPath $ init file) (BS8.unpack path) | path <- maybe [] (importsOf . snd) (Map.lookup file inFolders) ]
  imported folders here path
    | any (`isPrefixOf` path) ["./", "../"] = parts (here </> path)
    | otherwise = parts $ fromMaybe path $ listToMaybe
        [ target <> drop (length name) path | (name, target) <- sortOn (Down . length . fst) (remapping <$> folders.remappings), name `isPrefixOf` path ]
  -- [folder:]name=target. Which folder it is for makes no difference in practice
  remapping text = let (name, target) = T.breakOn "=" text in (T.unpack $ T.takeWhileEnd (/= ':') name, T.unpack $ T.drop 1 target)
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
  parts = pathUnder absRoot
  relative path = if root `isPrefixOf` parts path then joinPath $ drop (length root) (parts path) else path

-- | The folders that lead to a file, and its name. That a/../b is b counts.
pathUnder :: FilePath -> FilePath -> [FilePath]
pathUnder absRoot = up . splitDirectories . normalise . (absRoot </>) . foundryPath absRoot
  where up = reverse . foldl' (\done part -> if part == ".." then drop 1 done else part : done) []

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
