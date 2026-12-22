-- | The only place that knows the sequence minimizer ("Echidna.Minimize").
--
-- PLACEHOLDER: that module is not part of this branch yet. Until it is, this
-- one only cuts the sequence after its target call and marks the certificate
-- as unproven, and a shard refuses to start unless @allowUnproven@ is set.
-- 'findingCalls' has the signature of the coming one and a stand-in body.
module Echidna.Cluster.Minimizer
  ( MinimizerResult(..)
  , minimizerProven
  , runMinimizer
  , findingCalls
  , initialStateHash
  ) where

import Control.Monad.Catch (MonadThrow)
import Control.Monad.Reader (MonadIO, MonadReader)
import Data.Aeson (Value, object, (.=))
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)

import EVM.Types hiding (Env)

import Echidna.Cluster.Points (callCoverage)
import Echidna.Types.Config qualified as Config
import Echidna.Types.Coverage.PointId (CoveragePointId)
import Echidna.Types.Tx (Tx)

data MinimizerResult
  = Shortened { txs :: [Tx], certificate :: Value }
  | NotMinimized Text

-- | Whether 'runMinimizer' proves what it returns.
minimizerProven :: Bool
minimizerProven = False

-- | Shorten a sequence, within a budget of replayed calls, so that its target
-- call keeps its outcome. Also returns how many calls it executed; when that
-- is not known it must be the whole budget, as the call accounting relies on it.
runMinimizer
  :: (MonadIO m, MonadThrow m, MonadReader Config.Env m)
  => Int           -- ^ Budget, replayed calls
  -> VM Concrete   -- ^ State before the sequence
  -> [Tx]
  -> Int           -- ^ Index of the target call
  -> m (MinimizerResult, Int)
runMinimizer _budget _vm txs target =
  pure (Shortened { txs = take (target + 1) txs, certificate = placeholderCertificate }, 0)

-- | Replay a sequence once and tell, for each wanted point, the first call that
-- reaches it, grouped by the index of the call. Points that no call reaches
-- are left out.
findingCalls
  :: (MonadIO m, MonadThrow m, MonadReader Config.Env m)
  => VM Concrete -> [Tx] -> Set CoveragePointId -> m [(Int, [CoveragePointId])]
findingCalls vm0 txs0 = go vm0 (zip [0 ..] txs0)
  where
  go _ [] _ = pure []
  go vm ((ix, tx):rest) wanted
    | Set.null wanted = pure []
    | otherwise = do
        (reached, vm') <- callCoverage vm tx
        let (here, later) = Set.partition (`Set.member` reached) wanted
        ([ (ix, Set.toList here) | not (Set.null here) ] ++) <$> go vm' rest later

placeholderCertificate :: Value
placeholderCertificate = object [ "proof" .= ("unproven placeholder" :: Text) ]

-- | Digest of the state all sequences start from: every account with code,
-- balance, nonce and storage, and the block. A shard without one is refused
-- by the hub, so failing is safe and returning a wrong hash is not.
initialStateHash :: (MonadIO m, MonadReader Config.Env m) => VM Concrete -> m (Either Text Text)
initialStateHash vm
  | Map.null vm.env.contracts = pure $ Left "the initial state has no contracts"
  | otherwise = pure . Right . T.pack . show . keccak' . encodeUtf8 . T.pack $ show
      ( [ (addr, c.codehash, c.balance, c.nonce, c.storage) | (addr, c) <- Map.toList vm.env.contracts ]
      , (vm.block.timestamp, vm.block.number, vm.block.coinbase, vm.block.prevRandao, vm.block.baseFee) )
