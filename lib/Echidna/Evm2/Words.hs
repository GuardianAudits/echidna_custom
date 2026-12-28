-- | What Haskell and the Rust library say to each other is lists of 64-bit words:
-- numbers and addresses are four of them, the lowest first; bytes are a length
-- and then words.
module Echidna.Evm2.Words where

import Control.Monad (replicateM)
import Control.Monad.State.Strict (StateT(..))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.DoubleWord (Word128(..), Word160(..), Word256(..))
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import Foreign (Ptr, castPtr, peek, plusPtr, withArrayLen)
import Foreign.C.Types (CSize)

import EVM.Types (Addr(..), W256(..))

-- * Writing

-- | Something in front of a list of words
type Words = [Word64] -> [Word64]

num :: W256 -> Words
num (W256 (Word256 (Word128 a b) (Word128 c d))) = ([d, c, b, a] ++)

address :: Addr -> Words
address (Addr (Word160 a (Word128 b c))) = ([c, b, fromIntegral a, 0] ++)

bytes :: ByteString -> Words
bytes bs = (fromIntegral (BS.length bs) :) . go bs
  where
    go rest | BS.null rest = id
            | otherwise = (BS.foldr' (\b w -> w * 256 + fromIntegral b) 0 (BS.take 8 rest) :) . go (BS.drop 8 rest)

word :: Int -> Words
word n = (fromIntegral n :)

flag :: Bool -> Words
flag on = word $ if on then 1 else 0

text :: Text -> Words
text = bytes . encodeUtf8

list :: (a -> Words) -> [a] -> Words
list one things = word (length things) . foldr ((.) . one) id things

-- | 0, or 1 and what there is
optional :: (a -> Words) -> Maybe a -> Words
optional = maybe (0 :) . fmap ((1 :) .)

withWords :: Words -> (Ptr Word64 -> CSize -> IO a) -> IO a
withWords ws act = withArrayLen (ws []) $ \n p -> act p (fromIntegral n)

-- * Reading

type Reader = StateT (Ptr Word64) IO

word64 :: Reader Word64
word64 = StateT $ \p -> do
  !w <- peek p
  pure (w, p `plusPtr` 8)

int :: Reader Int
int = fromIntegral <$> word64

getNum :: Reader W256
getNum = do
  d <- word64; c <- word64; b <- word64; a <- word64
  pure $! W256 (Word256 (Word128 a b) (Word128 c d))

getAddress :: Reader Addr
getAddress = do
  c <- word64; b <- word64; a <- word64; _ <- word64
  pure $! Addr (Word160 (fromIntegral a) (Word128 b c))

getBytes :: Reader ByteString
getBytes = do
  len <- int
  StateT $ \p -> do
    bs <- BS.packCStringLen (castPtr p, len)
    pure (bs, p `plusPtr` (8 * ((len + 7) `div` 8)))

getFlag :: Reader Bool
getFlag = (== 1) <$> word64

getOptional :: Reader a -> Reader (Maybe a)
getOptional one = getFlag >>= \there -> if there then Just <$> one else pure Nothing

times :: Reader a -> Reader [a]
times one = int >>= (`replicateM` one)
