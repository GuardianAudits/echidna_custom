-- | The settings hevm runs with.
module Echidna.Evm2.Precompiles (hevmSettings) where

import Control.Monad.State.Strict (evalStateT)
import Data.ByteString (ByteString)
import Data.Word (Word64)
import Foreign (alloca, peek)
import System.IO.Unsafe (unsafePerformIO)

import EVM.Effects (Config(..), MorePrecompiles(..), defaultConfig)
import EVM.Types (Addr)

import Echidna.Evm2.Foreign (available, c_free, c_precompile)
import Echidna.Evm2.Words

-- | hevm has no code for the precompiles 0x0a to 0x11 (blobs and BLS12-381), so it
-- asks that of evm2, whatever the engine. A build without evm2 has none: there hevm
-- cannot run such a call.
hevmSettings :: Config
hevmSettings
  | available = defaultConfig { morePrecompiles = MorePrecompiles precompile }
  | otherwise = defaultConfig

-- | What a call of a precompile costs and returns, no output when it fails. The same
-- call always has the same answer, so it need not be in 'IO'.
precompile :: Addr -> ByteString -> Maybe (Word64, Maybe ByteString)
precompile addr input = unsafePerformIO $
  withWords ((fromIntegral addr :) . bytes input) $ \p n -> alloca $ \len -> do
    out <- c_precompile p n len
    size <- peek len
    answer <- evalStateT (optional ((,) <$> word64 <*> optional getBytes)) out
    answer <$ c_free out size
  where
  optional get = word64 >>= \case
    0 -> pure Nothing
    _ -> Just <$> get
