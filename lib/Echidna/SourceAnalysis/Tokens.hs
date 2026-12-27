-- | The words, numbers, strings and signs of Solidity sources.
module Echidna.SourceAnalysis.Tokens
  ( Token(..), tokens, codeOf, importsOf, units, wholeNumber, isAddress
  ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.UTF8 qualified as UTF8
import Data.Char (chr, isAlpha, isAscii, isDigit, isHexDigit, isSpace)
import Data.Ratio (denominator, numerator, (%))
import Numeric (readHex)

data Token
  = Name ByteString   -- ^ also a keyword
  | Number ByteString -- ^ as it is written, without its unit
  | Text ByteString   -- ^ between quotes, as it is written
  | Hex ByteString    -- ^ the bytes of @hex"..."@, only after 'codeOf'
  | Sign Char
  deriving (Eq, Show)

-- | The tokens in which literals and expressions can stand: not those of pragmas,
-- imports and inline assembly. Strings are what they mean, without escapes, and
-- those that follow each other are one.
codeOf :: ByteString -> [Token]
codeOf = pick . tokens
  where
  pick = \case
    Name "pragma" : rest -> pick $ afterSemicolon rest
    Name "import" : rest -> pick $ afterSemicolon rest
    Name "assembly" : rest -> pick $ afterBlock rest
    Name "hex" : Text a : Name "hex" : Text b : rest -> pick $ Name "hex" : Text (a <> b) : rest
    Name "hex" : Text a : rest -> Hex (hexBytes a) : pick rest
    Name "unicode" : Text a : rest -> pick $ Text a : rest
    Text a : Name "unicode" : Text b : rest -> pick $ Text (a <> b) : rest
    Text a : Text b : rest -> pick $ Text (a <> b) : rest
    Text a : rest -> Text (unescape a) : pick rest
    token : rest -> token : pick rest
    [] -> []
  afterSemicolon = drop 1 . dropWhile (/= Sign ';')
  afterBlock = closing (0 :: Int) . dropWhile (/= Sign '{')
  closing depth = \case
    Sign '{' : rest -> closing (depth + 1) rest
    Sign '}' : rest -> if depth == 1 then rest else closing (depth - 1) rest
    _ : rest -> closing depth rest
    [] -> []

-- | The paths that a source file imports, as they are written.
importsOf :: ByteString -> [ByteString]
importsOf = pick . tokens
  where
  pick = \case
    Name "import" : rest -> let (statement, after) = break (== Sign ';') rest in take 1 [ path | Text path <- statement ] <> pick after
    _ : rest -> pick rest
    [] -> []

units :: [(ByteString, Rational)]
units =
  [ ("wei", 1), ("gwei", 10 ^ (9 :: Int)), ("szabo", 10 ^ (12 :: Int)), ("finney", 10 ^ (15 :: Int)), ("ether", 10 ^ (18 :: Int))
  , ("seconds", 1), ("minutes", 60), ("hours", 3600), ("days", 86400), ("weeks", 7 * 86400), ("years", 365 * 86400) ]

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

-- | The number that is written with this unit. Nothing for a fraction and for one
-- that has no room in a word.
wholeNumber :: Rational -> ByteString -> Maybe Integer
wholeNumber unit digits = case (* unit) <$> numberOf digits of
  Just n | denominator n == 1, numerator n < 2 ^ (256 :: Int) -> Just $ numerator n
  _ -> Nothing

-- | As in the compiler it is one by the count of its digits.
isAddress :: ByteString -> Bool
isAddress digits = "0x" `BS.isPrefixOf` digits && BS.length (BS8.filter (/= '_') digits) == 42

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

-- | The bytes of a string. With @\x@ they can be other than UTF-8.
unescape :: ByteString -> ByteString
unescape = BS.concat . pieces
  where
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

-- | @12_34@
hexBytes :: ByteString -> ByteString
hexBytes = pairs . BS8.filter isHexDigit
  where
  pairs text = case readHex $ BS8.unpack $ BS.take 2 text of
    [(n, "")] -> BS.cons (fromInteger n) $ pairs (BS.drop 2 text)
    _ -> ""
