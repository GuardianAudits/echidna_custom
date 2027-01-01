{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
-- | What Haskell and the Rust library say to each other is lists of 64-bit words:
-- numbers and addresses are four of them, the lowest first; bytes are a length
-- and then words.
module Echidna.Evm2.Words where

import Control.Monad (replicateM, when)
import Control.Monad.State.Strict (StateT(..))
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Unsafe (unsafeIndex)
import Data.DoubleWord (Word128(..), Word160(..), Word256(..))
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word64)
import Foreign (ForeignPtr, Ptr, castPtr, copyArray, mallocForeignPtrArray, peek, plusPtr, pokeElemOff, withArrayLen, withForeignPtr)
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
bytes bs = (fromIntegral size :) . go 0
  where
    size = BS.length bs
    go at end
      | at >= size = end
      | otherwise = let !w = wordAt at (min 8 (size - at) - 1) 0 in w : go (at + 8) end
    -- the first byte is the lowest, so it is the last one here
    wordAt :: Int -> Int -> Word64 -> Word64
    wordAt at n !w
      | n < 0 = w
      | otherwise = wordAt at (n - 1) (w `shiftL` 8 .|. fromIntegral (unsafeIndex bs (at + n)))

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

-- | Memory for what is sent to the library, with the number of words that fit. It is
-- used again for each request, so it is for one thread at a time.
newtype WordBuf = WordBuf (IORef (ForeignPtr Word64, Int))

newWordBuf :: IO WordBuf
newWordBuf = do
  buffer <- mallocForeignPtrArray size
  WordBuf <$> newIORef (buffer, size)
  where size = 256

-- | The same as 'withWords', in this memory. The action must not send anything else in
-- it: that would overwrite the words that it still has.
withWordsIn :: WordBuf -> Words -> (Ptr Word64 -> CSize -> IO a) -> IO a
withWordsIn (WordBuf ref) ws act = do
  (buffer, size) <- readIORef ref
  (filled, n) <- fill buffer size 0 (ws [])
  withForeignPtr filled $ \p -> act p (fromIntegral n)
  where
  fill buffer size from left = do
    (n, rest) <- withForeignPtr buffer $ \p -> put p size from left
    if null rest then pure (buffer, n) else do
      let !size' = 2 * size
      larger <- mallocForeignPtrArray size'
      withForeignPtr buffer $ \old -> withForeignPtr larger $ \new -> copyArray new old n
      when (size' <= mostKept) $ writeIORef ref (larger, size')
      fill larger size' n rest
  -- as many as fit, and gives back the others
  put :: Ptr Word64 -> Int -> Int -> [Word64] -> IO (Int, [Word64])
  put p size !n = \case
    w : rest | n < size -> pokeElemOff p n w >> put p size (n + 1) rest
    rest -> pure (n, rest)
  -- 512 KB. A whole state can be much larger, and no worker shall keep that much for it
  mostKept = 65536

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
