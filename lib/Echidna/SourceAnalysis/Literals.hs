-- | The numbers and strings that are written in Solidity sources. They are read
-- from the text, because not every compiler puts a syntax tree into its output.
-- They are the literals of the expressions, as in the tree of solc: what is in
-- comments, pragmas, imports and inline assembly does not count.
module Echidna.SourceAnalysis.Literals
  ( Literals(..), literalsIn, literalsOf, enumsOf
  , ProjectCode(..), projectCode, readProjectCode, describeCode
  ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.UTF8 qualified as UTF8
import Data.Char (chr, isAlpha, isAscii, isDigit, isHexDigit, isSpace)
import Data.List (intercalate, isPrefixOf, isSuffixOf, partition, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Ord (Down(..))
import Data.Ratio ((%))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Numeric (readHex)
import System.Directory (makeAbsolute)
import System.Environment (lookupEnv)
import System.FilePath (joinPath, normalise, splitDirectories, takeDirectory, (</>))

import EVM.ABI (AbiType)
import EVM.Solidity (SourceCache(..))

import Echidna.Solidity.Foundry (ProjectFolders(..), foundryPath, projectFolders)

data Literals = Literals
  { numbers :: Set Integer
    -- ^ With their unit: @1 days@ is 86400. As they are written, so never
    -- negative; what is left of a fraction is cut off
  , strings :: Set ByteString
    -- ^ What the string is, without quotes and escapes
  } deriving (Eq, Show)

instance Semigroup Literals where
  a <> b = Literals (a.numbers <> b.numbers) (a.strings <> b.strings)

instance Monoid Literals where
  mempty = Literals mempty mempty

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
  profile <- fromMaybe "default" <$> lookupEnv "FOUNDRY_PROFILE"
  let code = projectCode more tested absRoot folders cache
  pure code { from = maybe "" (const $ "profile " <> profile <> ", ") folders <> code.from }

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
    Just folders -> ("folders " <> folders.src <> " and " <> folders.test, (`isIn` [folders.src, folders.test]))
    Nothing -> ("no foundry.toml that forge can read, all but " <> intercalate ", " libraries, not . (`isIn` libraries))
  libraries = ["lib", "node_modules", "script"]
  isIn path = any $ \folder -> parts folder `isPrefixOf` parts path
  root = parts "."
  parts = splitDirectories . normalise . (absRoot </>) . foundryPath absRoot
  relative path = if root `isPrefixOf` parts path then joinPath $ drop (length root) (parts path) else path

-- | For the log: whoever reads it sees whether the protocol is missing.
describeCode :: ProjectCode -> String
describeCode code = show (Set.size code.literals.numbers) <> " numbers and " <> show (Set.size code.literals.strings)
  <> " strings from " <> show code.files <> " files (" <> code.from <> "), left out " <> show (length code.leftOut) <> " files"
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
literalsOf = collect . tokens
  where
  collect = \case
    [] -> mempty
    Name "pragma" : rest -> collect $ afterSemicolon rest
    Name "import" : rest -> collect $ afterSemicolon rest
    Name "assembly" : rest -> collect $ afterBlock rest
    -- these are not strings but bytes, and a kind of their own in solc's tree
    Name prefix : Text _ : rest | prefix `elem` ["hex", "unicode"] -> collect $ Name prefix : rest
    Number digits : Name name : rest | Just unit <- lookup name units -> number unit digits <> collect rest
    Number digits : rest -> number 1 digits <> collect rest
    -- strings that follow each other are one
    Text a : Text b : rest -> collect $ Text (a <> b) : rest
    Text a : rest -> string a <> collect rest
    _ : rest -> collect rest

  number unit digits = mempty { numbers = foldMap (Set.singleton . truncate . (* unit)) (numberOf digits) }
  string text = mempty { strings = foldMap Set.singleton (unescape text) }

  afterSemicolon = drop 1 . dropWhile (/= Sign ';')
  afterBlock = closing (0 :: Int) . dropWhile (/= Sign '{')
  closing depth = \case
    Sign '{' : rest -> closing (depth + 1) rest
    Sign '}' : rest -> if depth == 1 then rest else closing (depth - 1) rest
    _ : rest -> closing depth rest
    [] -> []

units :: [(ByteString, Rational)]
units =
  [ ("wei", 1), ("gwei", 10 ^ (9 :: Int)), ("szabo", 10 ^ (12 :: Int)), ("finney", 10 ^ (15 :: Int)), ("ether", 10 ^ (18 :: Int))
  , ("seconds", 1), ("minutes", 60), ("hours", 3600), ("days", 86400), ("weeks", 7 * 86400), ("years", 365 * 86400) ]

data Token
  = Name ByteString   -- ^ also a keyword
  | Number ByteString -- ^ as it is written, without its unit
  | Text ByteString   -- ^ between quotes, as it is written
  | Sign Char
  deriving Eq

tokens :: ByteString -> [Token]
tokens source = case BS8.uncons source of
  Nothing -> []
  Just (c, rest)
    | "//" `BS.isPrefixOf` source -> tokens $ BS8.dropWhile (`notElem` ("\r\n" :: String)) source
    | "/*" `BS.isPrefixOf` source -> tokens $ BS.drop 2 $ snd $ BS.breakSubstring "*/" $ BS.drop 2 source
    | c == '"' || c == '\'' -> let end = quoteEnd c rest in Text (BS.take end rest) : tokens (BS.drop (end + 1) rest)
    | isDigit c || c == '.' && startsWith isDigit rest -> token Number (numberLength source)
    | inName c -> token Name $ BS.length $ BS8.takeWhile inName source
    | isSpace c -> tokens $ BS8.dropWhile isSpace rest
    | otherwise -> Sign c : tokens rest
  where
  token kind len = kind (BS.take len source) : tokens (BS.drop len source)
  inName c = isAscii c && (isAlpha c || isDigit c) || c == '_' || c == '$'

startsWith :: (Char -> Bool) -> ByteString -> Bool
startsWith p = maybe False (p . fst) . BS8.uncons

-- | Where the string ends that starts here. A backslash keeps the next character in it.
quoteEnd :: Char -> ByteString -> Int
quoteEnd quote text = case BS8.findIndex (`elem` [quote, '\\']) text of
  Nothing -> BS.length text
  Just i | BS8.index text i == quote -> i
         | otherwise -> i + 2 + quoteEnd quote (BS.drop (i + 2) text)

-- | @0xff@, @1_000@, @.5@, @1.5e-3@
numberLength :: ByteString -> Int
numberLength source
  | "0x" `BS.isPrefixOf` source = 2 + count (\c -> isHexDigit c || c == '_') (BS.drop 2 source)
  | otherwise = whole + fraction + power
  where
  count p = BS.length . BS8.takeWhile p
  digits = count (\c -> isDigit c || c == '_')
  whole = digits source
  fraction = case BS8.uncons (BS.drop whole source) of
    Just ('.', rest) | startsWith isDigit rest -> 1 + digits rest
    _ -> 0
  power = case BS8.uncons (BS.drop (whole + fraction) source) of
    Just (e, rest) | e `elem` ("eE" :: String) ->
      let sign = if startsWith (== '-') rest then 1 else 0
      in if startsWith isDigit (BS.drop sign rest) then 1 + sign + digits (BS.drop sign rest) else 0
    _ -> 0

-- | Nothing for a number that the compiler refuses too: it has no more than
-- 4096 bits for one, which are 1234 digits.
numberOf :: ByteString -> Maybe Rational
numberOf written
  | "0x" `BS.isPrefixOf` digits = case readHex $ BS8.unpack $ BS.drop 2 digits of
      [(n, "")] -> Just $ n % 1
      _ -> Nothing
  | abs exponent10 > 1234 = Nothing
  | exponent10 >= 0 = Just $ mantissa * 10 ^ exponent10
  | otherwise = Just $ mantissa / 10 ^ negate exponent10
  where
  digits = BS8.filter (/= '_') written
  (base, power) = BS8.break (`elem` ("eE" :: String)) digits
  (whole, fraction) = BS.drop 1 <$> BS8.break (== '.') base
  integer = maybe 0 fst . BS8.readInteger
  mantissa = integer (whole <> fraction) % (10 ^ BS.length fraction)
  exponent10 = integer $ BS.drop 1 power

-- | Nothing for one that is not UTF-8, for which solc's tree has no value.
unescape :: ByteString -> Maybe ByteString
unescape text = if UTF8.replacement_char `elem` UTF8.toString plain then Nothing else Just plain
  where
  plain = BS.concat $ pieces text
  pieces t = case BS8.break (== '\\') t of
    (before, after) | BS.length after < 2 -> [before]
                    | otherwise -> before : escaped (BS8.index after 1) (BS.drop 2 after)
  escaped c rest = case c of
    'n' -> "\n" : pieces rest
    'r' -> "\r" : pieces rest
    't' -> "\t" : pieces rest
    'x' | Just n <- hex 2 -> BS.singleton (fromIntegral n) : pieces (BS.drop 2 rest)
    'u' | Just n <- hex 4 -> UTF8.fromString [chr n] : pieces (BS.drop 4 rest)
    '\n' -> pieces rest -- the string goes on in the next line
    _ -> BS8.singleton c : pieces rest
    where
    hex len = case readHex $ BS8.unpack $ BS.take len rest of
      [(n, "")] -> Just (n :: Int)
      _ -> Nothing
