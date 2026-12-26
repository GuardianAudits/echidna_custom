-- | The only place that knows the sequence minimizer ("Echidna.Minimize").
module Echidna.Cluster.Minimizer
  ( MinimizerResult(..)
  , minimizerProven
  , runMinimizer
  , initialStateHash
  ) where

import Control.Monad.Catch (MonadThrow)
import Control.Monad.Reader (MonadIO, MonadReader)
import Data.Aeson (Value, toJSON)
import Data.Text (Text)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Minimize
  (Certificate(..), Criterion(..), MinimizeOutcome(..), initialStateHash, minimizeSequenceWith)
import Echidna.Minimize.Replay (TouchedPoints)
import Echidna.Types.Config (Env)
import Echidna.Types.Tx (Tx)

data MinimizerResult
  = Shortened { txs :: [Tx], certificate :: Value, touched :: TouchedPoints }
  | NotMinimized Text

-- | Whether 'runMinimizer' proves what it returns.
minimizerProven :: Bool
minimizerProven = True

-- | Shorten a sequence, within a budget of replayed calls, so that its target
-- call keeps its outcome. Also returns how many calls it executed; when that
-- is not known it must be the whole budget, as the call accounting relies on it.
runMinimizer
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => Int           -- ^ Budget, replayed calls
  -> VM Concrete   -- ^ State before the sequence
  -> [Tx]
  -> Int           -- ^ Index of the target call
  -> m (MinimizerResult, Int)
runMinimizer budget vm sequence' target =
  minimizeSequenceWith TargetResult budget vm sequence' target >>= \case
    Minimized short proof touched ->
      pure (Shortened { txs = short, certificate = toJSON proof, touched }, proof.replayedCalls)
    NotDeterministic why -> pure (NotMinimized ("not deterministic: " <> why), budget)
    MinimizeFailed why -> pure (NotMinimized why, budget)
