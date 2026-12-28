-- | Which kinds of workers find a failure by themselves. A test is over for all when
-- one worker found it, so the test alone says only which kind was first. Here each
-- kind goes on until it has met the failure too. That is for the report at the end:
-- hevm does not run these failures, and nobody makes them shorter. And the first time
-- ends a sequence of a medusish worker, see 'Echidna.Types.Core.endAtFailure', so that
-- such a worker does the same beside other kinds as alone.
module Echidna.FoundBy (stillLooks, noteFound) where

import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.Maybe (isNothing)

import Echidna.Types.Config (Env(..))
import Echidna.Types.Core (CoreKind)
import Echidna.Types.Test (EchidnaTest)

-- | Whether this kind has not met the failure of this test yet. Always 'False' when
-- there is only one kind, but for medusish workers.
stillLooks :: Env -> CoreKind -> IORef EchidnaTest -> IO Bool
stillLooks env kind test = case env.foundBy of
  Nothing -> pure False
  Just found -> isNothing . lookup (kind, test) <$> readIORef found

-- | A worker of this kind met the failure after so many calls of its own. Says
-- whether it is the first of its kind.
noteFound :: Env -> CoreKind -> IORef EchidnaTest -> Int -> IO Bool
noteFound env kind test calls = case env.foundBy of
  Nothing -> pure False
  Just ref -> atomicModifyIORef' ref $ \found -> case lookup (kind, test) found of
    Just _ -> (found, False)
    Nothing -> (((kind, test), calls) : found, True)
