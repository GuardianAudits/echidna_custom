{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE RecordWildCards #-}

-- | The hub's decisions, as a pure state machine: who may deliver which
-- coverage, what goes to whom, and which breaks are the same.
module Echidna.Cluster.Hub.State
  ( HubConf(..)
  , HubState(..)
  , ConnId
  , Input(..)
  , Effect(..)
  , LogRecord(..)
  , Session(..)
  , ShardTally(..)
  , BreakGroup(..)
  , StoredBreak(..)
  , BreakKey(..)
  , BreakCause(..)
  , breakKey
  , withoutNumbers
  , emptyHub
  , step
  , applyRecord
  , hubStatus
  ) where

import Data.Aeson
import Data.Char (isAlphaNum, isDigit, isHexDigit)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

import Echidna.Cluster.Protocol
import Echidna.Types.Cluster hiding (foreignShare, totalCalls)
import Echidna.Types.Coverage.PointId (CoveragePointId)

data HubConf = HubConf
  { reservationTimeout :: !Double
    -- ^ Seconds a shard has to deliver what it was asked for
  , allowUnproven :: !Bool
    -- ^ Take sequences whose certificate proves nothing
  } deriving (Eq, Show)

-- | Given by the server to every connection.
type ConnId = Int

data HubState = HubState
  { hubId :: !Text
  , reference :: !(Maybe BuildReference)
    -- ^ Set by the first shard; the others must match
  , known :: !(Set CoveragePointId)
    -- ^ Delivered by some shard
  , reservations :: !(Map (ShardName, OfferId) Reservation)
  , sequences :: !(Map Int ImportedSequence)
  , breakIds :: !(Set Text)
  , breaks :: !(Map BreakKey BreakGroup)
  , sessions :: !(Map ConnId Session)
  , shards :: !(Map ShardName ShardTally)
  } deriving (Eq, Show)

data Reservation = Reservation
  { reserved :: !(Set CoveragePointId)
  , expires :: !Double
  } deriving (Eq, Show)

data Session = Session
  { shard :: !ShardName
  , runId :: !Text
  , cursor :: !Int
    -- ^ Highest sequence sent or known to the shard
  , credit :: !Int
    -- ^ Sequences it still has room for
  } deriving (Eq, Show)

data ShardTally = ShardTally
  { points :: !Int
    -- ^ Points this shard delivered first
  , sequences :: !Int
  , breaks :: !Int
  , mismatches :: !Int
    -- ^ Imports that did not do there what was promised
  , latest :: !(Maybe ShardStats)
  } deriving (Eq, Show)

-- | Which breaks count as the same: equal handler and equal reason, apart from
-- the numbers in it. Without a reason nothing says that two breaks are the
-- same, so each one gets a group of its own.
data BreakKey = BreakKey
  { handler :: !Text
  , sameAs :: !BreakCause
  } deriving (Eq, Ord, Show)

data BreakCause
  = KnownReason !Text
  | UnknownReason !Text
    -- ^ Holds the id of the break
  deriving (Eq, Ord, Show)

breakKey :: BreakReport -> BreakKey
breakKey b = BreakKey
  { handler = b.handler
  , sameAs = case b.reason of
      Just reason | not (T.null (T.strip reason)) -> KnownReason (withoutNumbers reason)
      _ -> UnknownReason b.breakId
  }

-- | Replace every number, decimal or hexadecimal, by @#@: assertion texts
-- contain the compared values. A minus sign goes too. Digits that belong to a
-- name stay, as in @token0@ and in the property id @LIQ-01@: two properties
-- must not become one.
withoutNumbers :: Text -> Text
withoutNumbers = T.concat . go False
  where
    go inName t = case T.uncons t of
      Nothing -> []
      Just (c, rest)
        | c == '-', Just (d, _) <- T.uncons rest, isDigit d, not inName -> go False rest
        | isDigit c && not inName -> "#" : go False (T.drop (numberLength t) t)
        | otherwise -> T.singleton c : go (isAlphaNum c || c == '_' || (c == '-' && inName)) rest
    numberLength t = case T.takeWhile isHexDigit <$> T.stripPrefix "0x" t of
      Just digits | not (T.null digits) -> 2 + T.length digits
      _ -> T.length (T.takeWhile isDigit t)

data BreakGroup = BreakGroup
  { count :: !Int
  , foundBy :: !(Set ShardName)
  , firstBreak :: !Text
  } deriving (Eq, Show)

data StoredBreak = StoredBreak
  { shard :: !ShardName
  , break' :: !BreakReport
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

data Input
  = Joined !ConnId !Hello
    -- ^ The token was checked already
  | Received !ConnId !ShardMessage
  | Left' !ConnId

-- | In this order: everything to persist is on disk before anything is sent.
data Effect
  = Persist !LogRecord
  | Send !ConnId !HubMessage
  | Close !ConnId
  deriving (Eq, Show)

-- | What the append-only log holds; replaying it rebuilds the state.
data LogRecord
  = LogHub { ident :: !Text }
  | LogReference { build :: !BuildReference }
  | LogSequence { accepted :: !ImportedSequence, certificate :: !Value }
  | LogBreak { stored :: !StoredBreak }
  | LogMismatch { shard :: !ShardName, report :: !MismatchReport }
  deriving (Eq, Show, Generic)

instance ToJSON LogRecord where
  toJSON = genericToJSON taggedOptions
  toEncoding = genericToEncoding taggedOptions

instance FromJSON LogRecord where
  parseJSON = genericParseJSON taggedOptions

emptyHub :: Text -> HubState
emptyHub hubId = HubState
  { hubId, reference = Nothing, known = mempty, reservations = mempty, sequences = mempty
  , breakIds = mempty, breaks = mempty, sessions = mempty, shards = mempty }

emptyTally :: ShardTally
emptyTally = ShardTally 0 0 0 0 Nothing

tally :: ShardName -> (ShardTally -> ShardTally) -> HubState -> HubState
tally name f st = st { shards = Map.alter (Just . f . maybe emptyTally id) name st.shards }

-- | The part of the state that survives a restart changes only here.
applyRecord :: LogRecord -> HubState -> HubState
applyRecord record st = case record of
  LogHub { ident } -> let HubState {..} = st in HubState { hubId = ident, .. }
  LogReference { build } -> let HubState {..} = st in HubState { reference = Just build, .. }
  LogSequence { accepted = s } ->
    let new = s.points Set.\\ st.known
    in tally s.origin (\t -> ShardTally (t.points + Set.size new) (t.sequences + 1) t.breaks t.mismatches t.latest)
         (setSequences (Map.insert s.number s st.sequences) (st.known <> s.points))
  LogBreak { stored }
    | stored.break'.breakId `Set.member` st.breakIds -> st
    | otherwise ->
        let b = stored.break'
            merge new old = BreakGroup (old.count + new.count) (old.foundBy <> new.foundBy) old.firstBreak
            group = BreakGroup { count = 1, foundBy = Set.singleton stored.shard, firstBreak = b.breakId }
        in tally stored.shard (\t -> ShardTally t.points t.sequences (t.breaks + 1) t.mismatches t.latest)
             (setBreaks (Set.insert b.breakId st.breakIds)
                        (Map.insertWith merge (breakKey b) group st.breaks))
  LogMismatch { shard } ->
    tally shard (\t -> t { mismatches = t.mismatches + 1 }) st
  where
    setSequences s k = st { sequences = s, known = k } :: HubState
    setBreaks ids b = st { breakIds = ids, breaks = b } :: HubState

step :: HubConf -> Double -> Input -> HubState -> (HubState, [Effect])
step conf now input st0 = case input of
  Joined conn hello -> joined conn hello
  Left' conn -> (st { sessions = Map.delete conn st.sessions }, [])
  Received conn message -> case Map.lookup conn st.sessions of
    -- closed in the meantime
    Nothing -> (st, [])
    Just session -> received conn session message
  where
  st = st0 { reservations = Map.filter ((> now) . (.expires)) st0.reservations }

  joined conn hello
    | hello.protocol /= protocolVersion =
        reject $ "the hub speaks protocol " <> tshow protocolVersion <> ", the shard " <> tshow hello.protocol
    | not (validShardName hello.shard) = reject "invalid shard name"
    | not (validStateHash hello.build.stateHash) =
        reject "this shard has no valid hash of its initial state, so nothing shows that it matches"
    | not hello.proven && not conf.allowUnproven =
        reject "this build of Echidna does not prove its sequences"
    | Just why <- mismatch = reject why
    | Just (other, _) <- sameName, sameRun other = welcome (Map.keys twins)
    | isJust sameName = reject $ "a shard named " <> hello.shard <> " is connected already"
    | otherwise = welcome []
    where
      reject why = (st, [Send conn (Rejected why), Close conn])
      twins = Map.filter ((== hello.shard) . (.shard)) st.sessions
      sameName = Map.lookupMin twins
      sameRun other = ((.runId) <$> Map.lookup other st.sessions) == Just hello.runId
      mismatch = st.reference >>= \ref -> fmap (\(what, a, b) ->
          what <> " differs: the cluster has " <> a <> ", this shard " <> b) $
        find (\(_, a, b) -> a /= b)
          [ ("Echidna version", ref.echidnaVersion, hello.build.echidnaVersion)
          , ("fork block", tshow ref.forkBlock, tshow hello.build.forkBlock)
          , ("coverageEdges", tshow ref.coverageEdges, tshow hello.build.coverageEdges)
          , ("initial state", fromMaybe "none" ref.stateHash, fromMaybe "none" hello.build.stateHash) ]
      -- the same process again: its old connection is dead
      welcome old =
        let first = [ LogReference hello.build | Nothing <- [st.reference] ]
            session = Session { shard = hello.shard, runId = hello.runId, cursor = 0, credit = 0 }
            st' = tally hello.shard id $ foldr applyRecord st first
        in ( st' { sessions = Map.insert conn session (foldr Map.delete st'.sessions old) }
           , map Persist first <> map Close old <> [Send conn (Welcome st.hubId)] )

  received conn session message = case message of
    -- a stale credit must not add up with this one
    Ready { cursor, credit } ->
      let session' = Session { shard = session.shard, runId = session.runId
                             , cursor = max 0 cursor, credit = max 0 credit }
      in pump $ st { sessions = Map.insert conn session' st.sessions }

    Offer { offer, points = PointSet offeredPoints }
      | Set.null new -> (st, [Send conn NotWanted { offer, retryAfter = Nothing }])
      | Set.null free -> (st, [Send conn NotWanted { offer, retryAfter = Just (ceiling (freeAt - now)) }])
      | otherwise ->
          let reservation = Reservation { reserved = free, expires = now + conf.reservationTimeout }
          in ( st { reservations = Map.insert (session.shard, offer) reservation st.reservations }
             , [Send conn Wanted { offer, wanted = Set.size free }] )
      where
        new = offeredPoints Set.\\ st.known
        others = Map.elems $ Map.delete (session.shard, offer) st.reservations
        free = foldr (\r acc -> acc Set.\\ r.reserved) new others
        freeAt = maximum (now + 1 : [ r.expires | r <- others, not (Set.disjoint r.reserved new) ])

    Sequence { offer, handler, points = PointSet points, txs, certificate }
      | not (isJust (certificateCriterion certificate) || conf.allowUnproven) ->
          (released offer, [Send conn NotWanted { offer, retryAfter = Nothing }])
      | null txs || points `Set.isSubsetOf` st.known ->
          (released offer, [Send conn NotWanted { offer, retryAfter = Nothing }])
      | otherwise ->
          let number = maybe 1 ((+ 1) . fst) (Map.lookupMax st.sequences)
              record = LogSequence
                { accepted = ImportedSequence { number, origin = session.shard, handler, points, txs }
                , certificate }
              (st', sends) = pump (applyRecord record (released offer))
          in (st', Persist record : Send conn (Accepted offer) : sends)
      where released = release session.shard

    Abandon { offer } -> (release session.shard offer, [])

    Break { breakId, handler, cause, outcome, txs }
      | breakId `Set.member` st.breakIds -> (st, [Send conn (BreakAck breakId)])
      | otherwise ->
          let record = LogBreak StoredBreak
                { shard = session.shard, break' = BreakReport { breakId, handler, reason = cause, outcome, txs } }
          in (applyRecord record st, [Persist record, Send conn (BreakAck breakId)])

    Mismatch { report } ->
      let record = LogMismatch { shard = session.shard, report }
      in (applyRecord record st, [Persist record])

    Stats { stats } -> (tally session.shard (\t -> t { latest = Just stats }) st, [])

  release shard offer = st { reservations = Map.delete (shard, offer) st.reservations }

-- | Send every shard the sequences of others it has room for.
pump :: HubState -> (HubState, [Effect])
pump st = (st { sessions = fst <$> served }, concatMap snd (Map.elems served))
  where
    served = Map.mapWithKey serve st.sessions
    serve conn s
      | s.credit <= 0 = (s, [])
      | otherwise =
          let (_, new) = Map.split s.cursor st.sequences
              batch = take s.credit [ q | q <- Map.elems new, q.origin /= s.shard ]
              cursor = maximum (s.cursor : map (.number) batch)
          in ( Session { shard = s.shard, runId = s.runId, cursor, credit = s.credit - length batch }
             , [ Send conn (importMessage q) | q <- batch ] )

tshow :: Show a => a -> Text
tshow = T.pack . show

-- | Summary for the status file.
hubStatus :: Double -> HubState -> Value
hubStatus now st = object
  [ "hub" .= st.hubId
  , "reference" .= st.reference
  , "points" .= Set.size st.known
  , "sequences" .= Map.size st.sequences
  , "reservations" .= Map.size (Map.filter ((> now) . (.expires)) st.reservations)
  , "import_mismatches" .= sum ((.mismatches) <$> st.shards)
  , "breaks" .=
      [ object [ "handler" .= key.handler, "reason" .= reasonText key.sameAs, "count" .= g.count
               , "found_by" .= g.foundBy, "first" .= g.firstBreak ]
      | (key, g) <- Map.toList st.breaks ]
  , "shards" .= Map.mapWithKey shardStatus st.shards
  ]
  where
    reasonText = \case
      KnownReason text -> text
      UnknownReason _ -> "reason unknown"
    connected = Set.fromList ((.shard) <$> Map.elems st.sessions)
    shardStatus name t = object
      [ "connected" .= (name `Set.member` connected)
      , "points" .= t.points
      , "sequences" .= t.sequences
      , "breaks" .= t.breaks
      , "import_mismatches" .= t.mismatches
      , "foreign_share" .= ((.foreignShare) <$> t.latest)
      , "stats" .= t.latest
      ]
