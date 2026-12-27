-- | What the constant expressions of a source file are worth, and which type
-- they have: @type(uint24).max@, @2 ** 32 - 1@, @uint8(7)@, @address(0x11)@.
-- These are the cases that Foundry works out for its dictionary, in
-- crates/evm/fuzz/src/strategies/literals.rs. Names of constants are not looked
-- up there either: of @K - 1@ only the 1 counts.
module Echidna.SourceAnalysis.Constants (constantsIn) where

import Control.Monad.State.Strict (State, execState, gets, modify')
import Data.Bits (complement, shiftL, shiftR, testBit, xor, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.Char (isDigit)
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

import EVM.Types (keccak')

import Echidna.SourceAnalysis.Tokens

-- | Every constant expression with its type, and every part of one. A number that
-- stands alone is not among them. The value is the word that the ABI writes for it: -5 is
-- 2^256 - 5, and a @bytes4@ stands in the four highest bytes.
constantsIn :: [Token] -> Set (Text, Integer)
constantsIn source = (.found) $ execState (upTo Nothing) $ Reading source mempty

-- * Values

data Value
  = Whole { raw :: Integer, signed :: Bool, width :: Maybe Integer }
    -- ^ A whole number as the lowest bits of a word. It has a width if there is
    -- a type in the expression, in bits
  | Bytes { raw :: Integer, size :: Integer }
    -- ^ @bytesN@, here they are the lowest bytes

data Type = Uint Integer | Int Integer | FixedBytes Integer | Address

plain :: Integer -> Value
plain n = Whole { raw = n, signed = False, width = Nothing }

lowBits :: Integer -> Integer -> Integer
lowBits bits n = n .&. (2 ^ bits - 1)

whole :: Bool -> Maybe Integer -> Integer -> Value
whole signed width n = Whole { raw = lowBits (fromMaybe 256 width) n, signed, width }

-- | With its sign.
number :: Value -> Integer
number value
  | value.signed, testBit value.raw (fromInteger bits - 1) = value.raw - 2 ^ bits
  | otherwise = value.raw
  where bits = fromMaybe 256 value.width

fits :: Bool -> Integer -> Integer -> Bool
fits signed bits n = if signed then -(2 ^ (bits - 1)) <= n && n < 2 ^ (bits - 1) else 0 <= n && n < 2 ^ bits

elementary :: ByteString -> Maybe Type
elementary = \case
  "address" -> Just Address
  "uint" -> Just $ Uint 256
  "int" -> Just $ Int 256
  name -> case BS8.readInteger <$> BS8.span (not . isDigit) name of
    ("uint", Just (n, "")) | n `elem` [8, 16 .. 256] -> Just $ Uint n
    ("int", Just (n, "")) | n `elem` [8, 16 .. 256] -> Just $ Int n
    ("bytes", Just (n, "")) | n `elem` [1 .. 32] -> Just $ FixedBytes n
    _ -> Nothing

cast :: Type -> Value -> Value
cast = \cases
  (Uint bits) value -> whole False (Just bits) (extended value)
  (Int bits) value -> whole True (Just bits) (extended value)
  Address value -> whole False (Just 160) (extended value)
  -- bytes keep their first ones, a number its last ones
  (FixedBytes n) Bytes { raw, size } -> Bytes { raw = raw `shiftL` fromInteger (8 * n) `shiftR` fromInteger (8 * size), size = n }
  (FixedBytes n) value -> Bytes { raw = lowBits (8 * n) (extended value), size = n }
  where
  extended = \case
    Bytes { raw } -> raw
    value -> lowBits 256 (number value)

-- | @type(T).min@ and @type(T).max@
bound :: Type -> ByteString -> Maybe Value
bound = \cases
  (Uint bits) "min" -> Just $ whole False (Just bits) 0
  (Uint bits) "max" -> Just $ whole False (Just bits) (2 ^ bits - 1)
  (Int bits) "min" -> Just $ whole True (Just bits) (2 ^ (bits - 1))
  (Int bits) "max" -> Just $ whole True (Just bits) (2 ^ (bits - 1) - 1)
  _ _ -> Nothing

negated :: Value -> Maybe Value
negated = \case
  value@Whole { width }
    -- -type(int8).min is no int8, but -uint8(200) is for Foundry
    | fits True (if value.signed then fromMaybe 256 width else 256) n -> Just $ whole True width n
    where n = negate (number value)
  _ -> Nothing

inverted :: Value -> Maybe Value
inverted = \case
  Whole { raw, signed, width } -> Just $ whole signed width (complement raw)
  Bytes {} -> Nothing

-- | Nothing where the contract would revert, and for everything that is no
-- arithmetic.
calculate :: ByteString -> Value -> Value -> Maybe Value
calculate operator a@Whole {} b@Whole {} = case operator of
  "&" -> bitwise $ a.raw .&. b.raw
  "|" -> bitwise $ a.raw .|. b.raw
  "^" -> bitwise $ a.raw `xor` b.raw
  "<<" -> bitwise $ if b.raw < 256 then a.raw `shiftL` fromInteger b.raw else 0
  ">>" | not signed -> bitwise $ if b.raw < 256 then a.raw `shiftR` fromInteger b.raw else 0
  "+" -> checked $ x + y
  "-" -> checked $ x - y
  "*" -> checked $ x * y
  "/" | y /= 0 -> inWord $ x `quot` y
  "%" | y /= 0 -> inWord $ x `rem` y
  -- a power this high would take all memory, and only that of 0, 1 and -1 fits
  "**" | y >= 256 -> if abs x <= 1 then inWord $ x ^ (2 - y `mod` 2) else Nothing
       | y >= 0 -> inWord $ x ^ y
  _ -> Nothing
  where
  signed = a.signed || b.signed
  width | operator `elem` ["<<", ">>", "**"] = a.width
        | otherwise = max a.width b.width
  bitwise = Just . whole signed width
  (x, y) = (number a, number b)
  -- Foundry has no value for a number that does not fit into its int256
  fitting = not signed || fits True 256 x && fits True 256 y
  -- without a type Foundry goes on with what is left in 256 bits
  checked n = if isNothing width && fitting then bitwise n else inWord n
  inWord n = if fitting && fits signed (fromMaybe 256 width) n then bitwise n else Nothing
calculate _ _ _ = Nothing

-- * Reading. An expression can stand anywhere. What is no part of one is passed
-- over, so declarations and statements need no rules of their own.

data Reading = Reading
  { ahead :: [Token]
  , found :: Set (Text, Integer)
  }

type Reader = State Reading

-- | What is known of an expression.
data Meaning
  = Constant Value
  | Quote ByteString -- ^ a string, or bytes
  | Named Type       -- ^ @uint8@
  | Limits Type      -- ^ @type(uint8)@
  | Word ByteString  -- ^ a name that may be a function
  | Unknown

goOn :: [Token] -> Reader ()
goOn rest = modify' $ \reading -> reading { ahead = rest }

keep :: Text -> Integer -> Reader ()
keep kind word = modify' $ \reading -> reading { found = Set.insert (kind, word) reading.found }

-- | Whatever has a value counts, also inside a larger expression.
constant :: Maybe Value -> Reader Meaning
constant Nothing = pure Unknown
constant (Just value) = do
  case value of
    Bytes { raw, size } -> keep ("bytes" <> shown size) (raw `shiftL` fromInteger (256 - 8 * size))
    Whole { signed, width } -> keep ((if signed then "int" else "uint") <> shown (fromMaybe 256 width)) (lowBits 256 $ number value)
  pure $ Constant value
  where shown = T.pack . show

-- | The expressions up to this sign, which are separated by commas. There can be
-- more than expressions, as in @(uint256 a, uint256 b)@.
upTo :: Maybe Char -> Reader [Meaning]
upTo end = item []
  where
  item before = gets (.ahead) >>= \case
    [] -> pure $ close before
    Sign c : rest | Just c == end -> goOn rest >> pure (close before)
    Sign ',' : rest -> goOn rest >> (close before <>) <$> item []
    Sign c : rest | c `elem` stops -> goOn rest >> item (Unknown : before)
    -- after these words begins an expression of its own
    Name word : rest | word `elem` ["return", "else", "do"] -> goOn rest >> item (Unknown : before)
    _ -> expression 1 >>= item . (: before)
  close = \case
    [] -> []
    [one] -> [one]
    _ -> [Unknown]

-- | These end an expression, whatever is missing in it.
stops :: String
stops = ")]};,"

-- | An expression whose operators bind at least this strongly.
expression :: Int -> Reader Meaning
expression level = operand >>= further
  where
  further left = gets (operatorAt . (.ahead)) >>= \case
    Just (operator, strength, rest) | strength >= level -> do
      goOn rest
      right <- expression $ if operator == "**" then strength else strength + 1
      further =<< case (left, right) of
        (Constant a, Constant b) -> constant $ calculate operator a b
        _ -> pure Unknown
    _ -> pure left

-- | The operator that is next, and how strongly it binds.
operatorAt :: [Token] -> Maybe (ByteString, Int, [Token])
operatorAt ahead = listToMaybe
  [ (operator, strength, drop len ahead)
  | len <- [4, 3, 2, 1]
  , let operator = BS8.pack [ c | Sign c <- take len ahead ]
  , BS8.length operator == len
  , (strength, operators) <- zip [1 ..] table
  , operator `elem` operators ]
  where
  table =
    [ ["=", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "<<=", ">>=", ">>>=", "=>", "?", ":"], ["||"], ["&&"], ["==", "!="], ["<", ">", "<=", ">="]
    , ["|"], ["^"], ["&"], ["<<", ">>", ">>>"], ["+", "-"], ["*", "/", "%"], ["**"] ]

operand :: Reader Meaning
operand = gets (.ahead) >>= \case
  Sign '-' : Sign '-' : rest -> unary rest $ const Nothing
  Sign '-' : rest -> unary rest negated
  Sign '~' : rest -> unary rest inverted
  Sign '!' : rest -> unary rest $ const Nothing
  Name word : rest | word `elem` ["new", "delete"] -> unary rest $ const Nothing
  Number digits : Name name : rest | Just unit <- lookup name units -> goOn rest >> constantOf (wholeNumber unit digits)
  Number digits : rest
    | isAddress digits, Just address <- wholeNumber 1 digits -> goOn rest >> keep "address" address >> after Unknown
    | otherwise -> goOn rest >> constantOf (wholeNumber 1 digits)
  Text text : rest -> goOn rest >> pure (Quote text)
  Hex bytes : rest -> goOn rest >> pure (Quote bytes)
  Name name : rest -> goOn rest >> after (maybe (Word name) Named $ elementary name)
  Sign '(' : rest -> do
    goOn rest
    inside <- upTo (Just ')')
    after =<< case inside of
      [Constant value] -> constant $ Just value
      [one] -> pure one
      _ -> pure Unknown
  Sign '[' : rest -> goOn rest >> upTo (Just ']') >> after Unknown
  Sign c : _ | c `elem` stops -> pure Unknown
  _ : rest -> goOn rest >> pure Unknown
  [] -> pure Unknown
  where
  -- it is among the numbers of the source already
  constantOf = pure . maybe Unknown (Constant . plain)
  unary rest result = do
    goOn rest
    operand >>= \case
      Constant value -> constant $ result value
      _ -> pure Unknown

-- | What can follow an operand and belongs to it.
after :: Meaning -> Reader Meaning
after meaning = gets (.ahead) >>= \case
  Sign '.' : Name name : rest -> goOn rest >> case meaning of
    Limits kind -> constant (bound kind name) >>= after
    _ -> after Unknown
  Sign '(' : rest -> goOn rest >> upTo (Just ')') >>= call meaning >>= after
  Sign '[' : rest -> goOn rest >> upTo (Just ']') >> after Unknown
  -- f{value: 1}(2)
  Sign '{' : rest@(Name _ : Sign ':' : _) -> goOn rest >> upTo (Just '}') >> after Unknown
  Sign '+' : Sign '+' : rest -> goOn rest >> pure Unknown
  Sign '-' : Sign '-' : rest | not $ isMinus rest -> goOn rest >> pure Unknown
  _ -> pure meaning
  where
  -- a - -1 is no a-- in front of a 1
  isMinus = \case
    Number _ : _ -> True
    Name _ : _ -> True
    Sign c : _ -> c `elem` ("(~" :: String)
    _ -> False

call :: Meaning -> [Meaning] -> Reader Meaning
call = \cases
  (Word "type") [Named kind] -> pure $ Limits kind
  (Word "keccak256") [Quote text] -> do
    let hash = toInteger $ keccak' text
    keep "bytes32" hash
    pure $ Constant $ plain hash
  (Named Address) [Constant value] -> do
    let address = cast Address value
    keep "address" address.raw
    pure $ Constant address
  (Named kind) [Constant value] -> constant $ Just $ cast kind value
  _ _ -> pure Unknown
