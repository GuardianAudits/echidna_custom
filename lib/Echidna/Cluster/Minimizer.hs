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
  , breakReason
  ) where

import Control.Monad (foldM)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.Reader (MonadIO, MonadReader, ask, runReaderT)
import Data.Aeson (Value, object, (.=))
import Data.ByteString.Lazy qualified as LBS
import Data.Map qualified as Map
import Data.Maybe (listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Tree (flatten)
import Data.Vector qualified as V

import EVM (traceForest)
import EVM.ABI (AbiType(..), AbiValue(..), Event(..), Indexed(..), decodeAbiValue)
import EVM.Dapp (DappInfo(..))
import EVM.Types hiding (Env)

import Echidna.Cluster.Points (callCoverage)
import Echidna.Exec (execTx)
import Echidna.SymExec.Symbolic (forceBuf, forceWord)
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

-- | Replay a falsifying sequence once and return the text of the assertion
-- that failed in its last call, if one can be found.
--
-- A suite emits AssertFail(reason) and then reverts. Echidna restores the state
-- from before the call, which drops the logs, so 'VM.logs' never has the text.
-- The trace survives the reset; it is only recorded with 'allEvents', which is
-- turned on for this replay.
breakReason
  :: (MonadIO m, MonadThrow m, MonadReader Config.Env m)
  => VM Concrete -> [Tx] -> m (Maybe Text)
breakReason vm0 txs = do
  env <- ask
  vm <- runReaderT (foldM (\vm tx -> snd <$> execTx vm tx) vm0 txs)
                   env { Config.cfg = env.cfg { Config.allEvents = True } }
  pure $ listToMaybe $ reverse
    [ text
    | tree <- traceForest vm, trace <- flatten tree
    , EventTrace _ bytes (topic:_) <- [trace.tracedata]
    , Just text <- [assertionText env.dapp (forceWord topic) (forceBuf bytes)] ]
  where
  assertionText dapp topic bytes = do
    Event name _ params <- Map.lookup topic dapp.eventMap
    let types = [ t | (_, t, NotIndexed) <- params ]
        values = decodeAbiValue (AbiTupleType (V.fromList types)) (LBS.fromStrict bytes)
    if not ("Assert" `T.isPrefixOf` name && "Fail" `T.isInfixOf` name) then Nothing else
      Just $ case values of
        AbiTuple vs | [AbiString s] <- V.toList vs -> decodeUtf8Lenient s
                    | otherwise -> name <> "(" <> T.intercalate ", " (T.pack . show <$> V.toList vs) <> ")"
        _ -> name
