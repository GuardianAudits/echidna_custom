-- | The numbers and strings that are written in Solidity sources. They are read
-- from the text, because not every compiler puts a syntax tree into its output.
-- They are the literals of the expressions, as in the tree of solc: what is in
-- comments, pragmas, imports and inline assembly does not count.
module Echidna.SourceAnalysis.Literals (Literals(..), literalsIn, literalsOf) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.UTF8 qualified as UTF8
import Data.Char (chr, isAlpha, isAscii, isDigit, isHexDigit, isSpace)
import Data.List (isSuffixOf)
import Data.Ratio ((%))
import Data.Set (Set)
import Data.Set qualified as Set
import Numeric (readHex)

import EVM.Solidity (SourceCache(..))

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
literalsIn cache = foldMap literalsOf [ text | (path, text) <- foldr (:) [] cache.files, ".sol" `isSuffixOf` path ]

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
