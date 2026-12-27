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
  , groupsByReason
  , reasonText
  , emptyHub
  , step
  , applyRecord
  , hubStatus
  ) where

import Data.Aeson
import Data.List (find, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

import Echidna.Cluster.BreakKey
import Echidna.Cluster.Protocol
import Echidna.Types.Cluster hiding (foreignShare, totalCalls)
import Echidna.Types.Coverage.PointId (CoveragePointId)
import Echidna.Types.Tx (Tx)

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
  , breakIds :: !(Map Text Text)
    -- ^ The group of each break
  , breaks :: !(Map Text BreakGroup)
    -- ^ By 'groupId'
  , sessions :: !(Map ConnId Session)
  , shards :: !(Map ShardName ShardTally)
  , contacts :: !(Map ShardName Double)
    -- ^ When each shard was last heard, not kept over a restart
  , declined :: !(Map ShardName (Map Text Int))
    -- ^ Offers and sequences that were not wanted, by reason; not kept either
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
  , mismatches :: !Int
    -- ^ Imports that did not do there what was promised
  , latest :: !(Maybe ShardStats)
  } deriving (Eq, Show)

-- | Breaks with the same handler and reason.
data BreakGroup = BreakGroup
  { key :: !BreakKey
  , reports :: !Int
    -- ^ Sequences that were sent in
  , hits :: !(Map (ShardName, Text) Int)
    -- ^ How often each process ran into it
  , foundBy :: !(Set ShardName)
  , firstBreak :: !Text
  , firstHow :: !(Maybe Text)
    -- ^ Which kind of worker ran into it first, and with what
  , firstAt :: !Double
  , lastAt :: !Double
  , shortest :: !(Int, Text)
    -- ^ Calls in the shortest sequence that was sent in, and its break
  , minimized :: !(Maybe (Int, Text))
    -- ^ Calls in the minimized sequence, and its break
  } deriving (Eq, Show)

data StoredBreak = StoredBreak
  { shard :: !ShardName
  , run :: !Text
    -- ^ The process that found it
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
  | LogHits { shard :: !ShardName, run :: !Text, totals :: ![BreakHits] }
  | LogMinimized { breakId :: !Text, handler :: !Text, txs :: ![Tx], certificate :: !Value }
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
  , breakIds = mempty, breaks = mempty, sessions = mempty, shards = mempty, contacts = mempty, declined = mempty }

emptyTally :: ShardTally
emptyTally = ShardTally 0 0 0 Nothing

tally :: ShardName -> (ShardTally -> ShardTally) -> HubState -> HubState
tally name f st = st { shards = Map.alter (Just . f . maybe emptyTally id) name st.shards }

-- | The part of the state that survives a restart changes only here.
applyRecord :: LogRecord -> HubState -> HubState
applyRecord record st = case record of
  LogHub { ident } -> let HubState {..} = st in HubState { hubId = ident, .. }
  LogReference { build } -> let HubState {..} = st in HubState { reference = Just build, .. }
  LogSequence { accepted = s } ->
    let new = s.points Set.\\ st.known
    in tally s.origin (\t -> ShardTally (t.points + Set.size new) (t.sequences + 1) t.mismatches t.latest)
         (setSequences (Map.insert s.number s st.sequences) (st.known <> s.points))
  LogBreak { stored }
    | stored.break'.breakId `Map.member` st.breakIds -> st
    | otherwise ->
        let b = stored.break'
            key = reportKey b
            merge new old = BreakGroup
              { key, reports = old.reports + 1, hits = Map.unionWith max new.hits old.hits
              , foundBy = old.foundBy <> new.foundBy
              , firstBreak = (if new.firstAt < old.firstAt then new else old).firstBreak
              , firstHow = (if new.firstAt < old.firstAt then new else old).firstHow
              , firstAt = min old.firstAt new.firstAt, lastAt = max old.lastAt new.lastAt
              , shortest = min old.shortest new.shortest, minimized = old.minimized }
            group = BreakGroup
              { key, reports = 1, hits = Map.singleton (stored.shard, stored.run) 1
              , foundBy = Set.singleton stored.shard, firstBreak = b.breakId, firstHow = b.foundHow, firstAt = b.foundAt, lastAt = b.foundAt
              , shortest = (length b.txs, b.breakId), minimized = Nothing }
        in setBreaks (Map.insert b.breakId (groupId key) st.breakIds) (Map.insertWith merge (groupId key) group st.breaks)
  LogHits { shard, run, totals } ->
    let count total g = g
          { hits = Map.insertWith max (shard, run) total.hits g.hits
          , lastAt = max g.lastAt total.lastAt, foundBy = Set.insert shard g.foundBy } :: BreakGroup
    in setBreaks st.breakIds $ foldr (\total -> Map.adjust (count total) total.group) st.breaks totals
  LogMinimized { breakId, txs } ->
    let keep g = setMinimized g (Just $ maybe id min g.minimized (length txs, breakId))
        setMinimized BreakGroup {..} m = BreakGroup { minimized = m, .. }
    in setBreaks st.breakIds $ maybe id (Map.adjust keep) (Map.lookup breakId st.breakIds) st.breaks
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
    Just session ->
      let (st', effects) = received conn session message
      in (st' { contacts = Map.insert session.shard now st'.contacts }, effects)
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
          [ ("build", ref.buildHash, hello.build.buildHash)
          , ("Echidna version", ref.echidnaVersion, hello.build.echidnaVersion)
          , ("chain", fromMaybe "none" ref.chainId, fromMaybe "none" hello.build.chainId)
          , ("fork block", tshow ref.forkBlock, tshow hello.build.forkBlock)
          , ("coverageEdges", tshow ref.coverageEdges, tshow hello.build.coverageEdges)
          , ("initial state", fromMaybe "none" ref.stateHash, fromMaybe "none" hello.build.stateHash) ]
      -- the same process again: its old connection is dead
      welcome old =
        let first = [ LogReference hello.build | Nothing <- [st.reference] ]
            session = Session { shard = hello.shard, runId = hello.runId, cursor = 0, credit = 0 }
            st' = (tally hello.shard id $ foldr applyRecord st first)
              { contacts = Map.insert hello.shard now st.contacts }
        in ( st' { sessions = Map.insert conn session (foldr Map.delete st'.sessions old) }
           , map Persist first <> map Close old <> [Send conn (Welcome st.hubId)] )

  received conn session message = case message of
    -- a stale credit must not add up with this one
    Ready { cursor, credit } ->
      let session' = Session { shard = session.shard, runId = session.runId
                             , cursor = max 0 cursor, credit = max 0 credit }
      in pump $ st { sessions = Map.insert conn session' st.sessions }

    Offer { offer, points = PointSet offeredPoints }
      | Set.null new -> (decline session.shard "known points" st, [Send conn NotWanted { offer, retryAfter = Nothing }])
      | Set.null free ->
          ( decline session.shard "reserved by another shard" st
          , [Send conn NotWanted { offer, retryAfter = Just (ceiling (freeAt - now)) }] )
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
          (decline session.shard "no proof" (released offer), [Send conn NotWanted { offer, retryAfter = Nothing }])
      | null txs || points `Set.isSubsetOf` st.known ->
          (decline session.shard "nothing new in the sequence" (released offer), [Send conn NotWanted { offer, retryAfter = Nothing }])
      | otherwise ->
          let number = maybe 1 ((+ 1) . fst) (Map.lookupMax st.sequences)
              record = LogSequence
                { accepted = ImportedSequence { number, origin = session.shard, handler, points, txs }
                , certificate }
              (st', sends) = pump (applyRecord record (released offer))
          in (st', Persist record : Send conn (Accepted offer) : sends)
      where released = release session.shard

    Abandon { offer } -> (release session.shard offer, [])

    Break { breakId, handler, cause, outcome, logs, foundAt, foundHow, txs }
      | breakId `Map.member` st.breakIds -> (st, [acknowledge st breakId])
      | otherwise ->
          let record = LogBreak StoredBreak
                { shard = session.shard, run = session.runId
                , break' = BreakReport { breakId, handler, reason = cause, outcome, logs, foundAt, foundHow, txs } }
              st' = applyRecord record st
          in (st', [Persist record, acknowledge st' breakId])

    -- only what is new, as the log keeps every record
    Hits { totals } ->
      let new total = case Map.lookup total.group st.breaks of
            Just g -> total.hits > Map.findWithDefault 0 (session.shard, session.runId) g.hits
            Nothing -> False
          record = LogHits { shard = session.shard, run = session.runId, totals = filter new totals }
      in if any new totals then (applyRecord record st, [Persist record]) else (st, [])

    MinimizedBreak { breakId, txs, certificate }
      | Just g <- groupOf st breakId, isNothing g.minimized, not (null txs)
      , isJust (certificateCriterion certificate) || conf.allowUnproven ->
          let record = LogMinimized { breakId, handler = g.key.handler, txs, certificate }
          in (applyRecord record st, [Persist record])
      | otherwise -> (st, [])

    Mismatch { report } ->
      let record = LogMismatch { shard = session.shard, report }
      in (applyRecord record st, [Persist record])

    Stats { stats } -> (tally session.shard (\t -> t { latest = Just stats }) st, [])

    where
      groupOf s breakId = Map.lookup breakId s.breakIds >>= \g -> Map.lookup g s.breaks
      -- one shard per group is asked, the one that found it first
      acknowledge s breakId = Send conn $ BreakAck breakId $
        case groupOf s breakId of
          Just g -> isNothing g.minimized && g.firstBreak == breakId
          Nothing -> False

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

-- | The groups that count, and the breaks without a reason.
groupsByReason :: HubState -> ([(Text, BreakGroup)], [(Text, BreakGroup)])
groupsByReason st = partition (knownReason . (.key) . snd) (Map.toList st.breaks)

reasonText :: BreakKey -> Text
reasonText key = case key.sameAs of
  KnownReason text -> text
  UnknownReason _ -> "reason unknown"

decline :: ShardName -> Text -> HubState -> HubState
decline shard why st = st { declined = Map.insertWith (Map.unionWith (+)) shard (Map.singleton why 1) st.declined }

-- | Summary for the status file.
hubStatus :: Double -> HubState -> Value
hubStatus now st = object
  [ "hub" .= st.hubId
  , "reference" .= st.reference
  , "points" .= Set.size st.known
  , "sequences" .= Map.size st.sequences
  , "reservations" .= Map.size (Map.filter ((> now) . (.expires)) st.reservations)
  , "import_mismatches" .= sum ((.mismatches) <$> st.shards)
  -- the number of breaks is the number of groups; those without a reason may
  -- or may not be the same as others, so they are not part of it
  , "break_groups" .= length withReason
  , "breaks" .= map groupStatus withReason
  , "breaks_with_unknown_reason" .= map groupStatus without
  , "shards" .= Map.mapWithKey shardStatus st.shards
  ]
  where
    (withReason, without) = groupsByReason st
    groupStatus (ident, g) = object
      [ "group" .= ident, "handler" .= g.key.handler
      , "reason" .= reasonText g.key
      , "reports" .= g.reports, "hits" .= sum g.hits, "found_by" .= g.foundBy
      , "first_at" .= g.firstAt, "last_at" .= g.lastAt, "first" .= g.firstBreak, "first_how" .= g.firstHow
      , "shortest" .= breakLength g.shortest, "minimized" .= (breakLength <$> g.minimized) ]
    breakLength (calls, ident) = object [ "break" .= ident, "calls" .= calls ]
    connected = Set.fromList ((.shard) <$> Map.elems st.sessions)
    shardStatus name t = object
      [ "connected" .= (name `Set.member` connected)
      , "seconds_since_contact" .= (round . (now -) <$> Map.lookup name st.contacts :: Maybe Int)
      , "points" .= t.points
      , "sequences" .= t.sequences
      , "break_groups" .= length [ () | (_, g) <- withReason, name `Set.member` g.foundBy ]
      , "breaks_with_unknown_reason" .= length [ () | (_, g) <- without, name `Set.member` g.foundBy ]
      , "import_mismatches" .= t.mismatches
      , "declined_offers" .= Map.findWithDefault mempty name st.declined
      , "foreign_share" .= ((.foreignShare) <$> t.latest)
      , "stats" .= t.latest
      ]
