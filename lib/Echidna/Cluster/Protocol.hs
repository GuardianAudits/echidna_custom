{-# LANGUAGE DeriveAnyClass #-}

-- | The messages between a shard and the hub: one JSON object per WebSocket
-- text message, in both directions.
module Echidna.Cluster.Protocol where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Char (isSpace)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Generics (Generic)

import EVM.Solidity (CodeType(..))
import EVM.Types (W256)

import Echidna.Types.Cluster
import Echidna.Types.Coverage.PointId
import Echidna.Types.Tx (Tx)

-- | Both sides must speak exactly this version.
protocolVersion :: Int
protocolVersion = 1

-- | Largest message either side accepts. A sequence of 100 calls with several
-- thousand points stays far below it.
maxMessageBytes :: Int
maxMessageBytes = 32 * 1024 * 1024

-- | What all shards of a cluster must have in common. Points and sequences
-- mean the same thing on two hosts only if all of this is equal.
data BuildReference = BuildReference
  { stateHash :: !(Maybe Text)
    -- ^ Digest of the state every sequence starts from. Computing it can fail,
    -- and such a shard is refused: nothing is known to match it.
  , buildHash :: !Text
    -- ^ Digest of all compiled code: equal builds have equal coverage points
  , chainId :: !(Maybe Text)
  , forkBlock :: !(Maybe Word64)
  , echidnaVersion :: !Text
  , coverageEdges :: !Bool
    -- ^ Without edge coverage a shard cannot confirm the edges of another one
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Hello = Hello
  { protocol :: !Int
  , token :: !Text
  , shard :: !ShardName
  , runId :: !Text
    -- ^ Differs between two processes that use the same name
  , build :: !BuildReference
  , proven :: !Bool
    -- ^ Whether this build proves the sequences it sends
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Shard to hub, after the hello.
data ShardMessage
  = Ready { cursor :: !Int, credit :: !Int }
    -- ^ Send up to @credit@ sequences numbered above @cursor@. The hub keeps
    -- the rest, so a slow shard loses nothing.
  | Offer { offer :: !OfferId, handler :: !Text, points :: !PointSet }
  | Sequence { offer :: !OfferId, handler :: !Text, points :: !PointSet, txs :: ![Tx], certificate :: !Value }
  | Abandon { offer :: !OfferId, reason :: !Text }
    -- ^ No sequence will come; frees the reservation
  | Break { breakId :: !Text, handler :: !Text, cause :: !(Maybe Text), outcome :: !Text, logs :: ![Text], foundAt :: !Double, foundHow :: !(Maybe Text), txs :: ![Tx] }
  | Hits { totals :: ![BreakHits] }
    -- ^ Totals since the process started, so they may be repeated
  | MinimizedBreak { breakId :: !Text, txs :: ![Tx], certificate :: !Value }
  | Mismatch { report :: !MismatchReport }
  | Stats { stats :: !ShardStats }
  deriving (Eq, Show, Generic)

instance ToJSON ShardMessage where
  toJSON = genericToJSON taggedOptions
  toEncoding = genericToEncoding taggedOptions

instance FromJSON ShardMessage where
  parseJSON = genericParseJSON taggedOptions

-- | Hub to shard.
data HubMessage
  = Welcome { hubId :: !Text }
  | Rejected { reason :: !Text }
  | Wanted { offer :: !OfferId, wanted :: !Int }
    -- ^ With the number of offered points that are free
  | NotWanted { offer :: !OfferId, retryAfter :: !(Maybe Int) }
    -- ^ With 'retryAfter' (seconds) the points are only reserved by another
    -- shard, which may still fail to deliver them.
  | Accepted { offer :: !OfferId }
  | BreakAck { breakId :: !Text, minimize :: !Bool }
    -- ^ With 'minimize' the hub has no shorter sequence for this group
  | Import { number :: !Int, origin :: !ShardName, handler :: !Text, points :: !PointSet, txs :: ![Tx] }
  deriving (Eq, Show, Generic)

instance ToJSON HubMessage where
  toJSON = genericToJSON taggedOptions
  toEncoding = genericToEncoding taggedOptions

instance FromJSON HubMessage where
  parseJSON = genericParseJSON taggedOptions

data ShardStats = ShardStats
  { counters :: !Counters
  , totalCalls :: !Int
  , foreignShare :: !Double
  , coverage :: !Int
    -- ^ Covered instructions
  , pool :: !Int
  , poolExpired :: !Int
  , poolEvicted :: !Int
  , importsWaiting :: !Int
  , candidatesWaiting :: !Int
  , findingsWaiting :: !Int
  , engine :: !(Maybe Text)
    -- ^ What runs the calls. A shard from before evm2 does not say
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | JSON with the constructor name in @type@.
taggedOptions :: Options
taggedOptions = defaultOptions
  { sumEncoding = TaggedObject { tagFieldName = "type", contentsFieldName = "contents" }
  , tagSingleConstructors = True
  }

-- * Points

-- | A set of points, grouped by code unit on the wire.
newtype PointSet = PointSet { unPointSet :: Set CoveragePointId }
  deriving (Eq, Show)

instance ToJSON PointSet where
  toJSON (PointSet points) = toJSON
    [ object
        [ "kind" .= (case kind of Creation -> "creation"; Runtime -> "runtime" :: Text)
        , "key" .= key
        , "depth" .= [ (p.slotIx, b) | p <- unit, DepthPoint b <- [p.point] ]
        , "result" .= [ (p.slotIx, b) | p <- unit, ResultPoint b <- [p.point] ]
        , "edge" .= [ p.slotIx | p <- unit, EdgePoint <- [p.point] ]
        ]
    | ((kind, key), unit) <- Map.toList byUnit ]
    where
      -- from the last to the first, so that every point goes to the front of its
      -- list: a shard's first record has several 100,000 points
      byUnit = Map.fromListWith (<>) [ ((p.unitKind, p.unitKey), [p]) | p <- Set.toDescList points ]

instance FromJSON PointSet where
  parseJSON v = PointSet . Set.fromList . concat <$> (mapM unit =<< parseJSON @[Value] v)
    where
      unit :: Value -> Parser [CoveragePointId]
      unit = withObject "unit" $ \o -> do
        kind <- o .: "kind" >>= \case
          "creation" -> pure Creation
          "runtime" -> pure Runtime
          other -> fail $ "unknown code kind " <> T.unpack other
        key :: W256 <- o .: "key"
        depth <- o .: "depth"
        result <- o .: "result"
        edge <- o .: "edge"
        pure $ [ CoveragePointId kind key pc (DepthPoint b) | (pc, b) <- depth ]
            <> [ CoveragePointId kind key pc (ResultPoint b) | (pc, b) <- result ]
            <> [ CoveragePointId kind key ix EdgePoint | ix <- edge ]

-- | Whether a state hash can be compared at all.
validStateHash :: Maybe Text -> Bool
validStateHash = maybe False (\h -> T.length h >= 32 && not (T.any isSpace h))

-- * Certificates

-- | What a proof covers: the outcome of the target call (result, return data,
-- logs and its complete coverage), or the whole state after it as well.
certificateCriteria :: [Text]
certificateCriteria = ["TargetResult", "StrictState"]

-- | The criterion a certificate names, if it is one the hub accepts.
certificateCriterion :: Value -> Maybe Text
certificateCriterion = \case
  Object o | Just (String c) <- KeyMap.lookup "criterion" o, c `elem` certificateCriteria -> Just c
  _ -> Nothing

-- * Stored forms of the exchanged data

instance ToJSON ImportedSequence where
  toJSON s = toJSON (importMessage s)

instance FromJSON ImportedSequence where
  parseJSON v = parseJSON v >>= \case
    Import { number, origin, handler, points = PointSet points, txs } ->
      pure ImportedSequence { number, origin, handler, points, txs }
    _ -> fail "not an import"

importMessage :: ImportedSequence -> HubMessage
importMessage s = Import
  { number = s.number, origin = s.origin, handler = s.handler, points = PointSet s.points, txs = s.txs }

instance ToJSON BreakReport where
  toJSON b = toJSON (breakMessage b)

instance FromJSON BreakReport where
  parseJSON v = parseJSON v >>= \case
    Break { breakId, handler, cause, outcome, logs, foundAt, foundHow, txs } ->
      pure BreakReport { breakId, handler, reason = cause, outcome, logs, foundAt, foundHow, txs }
    _ -> fail "not a break"

breakMessage :: BreakReport -> ShardMessage
breakMessage b = Break
  { breakId = b.breakId, handler = b.handler, cause = b.reason, outcome = b.outcome
  , logs = b.logs, foundAt = b.foundAt, foundHow = b.foundHow, txs = b.txs }
