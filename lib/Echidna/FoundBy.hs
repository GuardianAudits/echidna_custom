-- | Which kinds of workers find a failure by themselves. A test is over for all when
-- one worker found it, so the test alone says only which kind was first. Here each
-- kind goes on until it has met the failure too. That is for the report at the end:
-- hevm does not run these failures, and nobody makes them shorter.
module Echidna.FoundBy (stillLooks, noteFound) where

import Control.Monad (forM_)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.Maybe (isNothing)

import Echidna.Types.Config (Env(..))
import Echidna.Types.Core (CoreKind)
import Echidna.Types.Test (EchidnaTest)

-- | Whether this kind has not met the failure of this test yet. Always 'False' when
-- there is only one kind.
stillLooks :: Env -> CoreKind -> IORef EchidnaTest -> IO Bool
stillLooks env kind test = case env.foundBy of
  Nothing -> pure False
  Just found -> isNothing . lookup (kind, test) <$> readIORef found

-- | A worker of this kind met the failure after so many calls of its own.
noteFound :: Env -> CoreKind -> IORef EchidnaTest -> Int -> IO ()
noteFound env kind test calls = forM_ env.foundBy $ \ref -> atomicModifyIORef' ref $ \found ->
  (maybe (((kind, test), calls) : found) (const found) (lookup (kind, test) found), ())
