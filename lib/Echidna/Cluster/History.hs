-- | What happened to the groups of breaks over the updates of a run, and what
-- people wrote about them. It is kept on the launcher, next to the hub's log
-- and outside of any build. Nothing in it can hide a group or take it out of
-- the total.
module Echidna.Cluster.History
  ( Entry(..)
  , BreakState(..)
  , readHistory
  , addToHistory
  , annotate
  , CarriedOver(..)
  , carryOver
  ) where

import Data.Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import GHC.Generics (Generic)
import System.Directory (doesFileExist)

import EVM.Types (keccak')

import Echidna.Cluster.BreakKey
import Echidna.Cluster.Hub.State
import Echidna.Cluster.Protocol (BuildReference)
import Echidna.Cluster.Replay (BreakReplay(..))
import Echidna.Types.Cluster

data Entry
  = StateSet
      { group :: !Text
      , state :: !BreakState
      , detail :: !Text
      , linked :: !(Maybe Text)
        -- ^ The group it turned into, or came from
      , reports, hits :: !Int
        -- ^ At that time. More than that later means that it failed again.
      , commit :: !Text
      , at :: !Double
      }
  | Note { group :: !Text, note :: !Text, by :: !Text, at :: !Double }
  deriving (Eq, Show, Generic)

data BreakState
  = Open
  | Changed
    -- ^ The same calls fail for another reason now
  | NotReproduced
    -- ^ The calls do not fail any more. That is not the same as fixed.
  deriving (Eq, Ord, Show, Generic)

entryOptions :: Options
entryOptions = defaultOptions { sumEncoding = TaggedObject "type" "contents" }

instance ToJSON Entry where toJSON = genericToJSON entryOptions
instance FromJSON Entry where parseJSON = genericParseJSON entryOptions

instance ToJSON BreakState where
  toJSON = String . \case Open -> "open"; Changed -> "changed"; NotReproduced -> "not reproduced"
instance FromJSON BreakState where
  parseJSON = withText "state" $ \case
    "open" -> pure Open
    "changed" -> pure Changed
    "not reproduced" -> pure NotReproduced
    other -> fail $ "unknown state " <> T.unpack other

-- | Oldest first. A line that was cut off is left out.
readHistory :: FilePath -> IO (Either String [Entry])
readHistory path = do
  exists <- doesFileExist path
  if not exists then pure (Right []) else do
    content <- BSC.readFile path
    pure $ traverse eitherDecodeStrict' $ BSC.lines $ fst $ BSC.breakEnd (== '\n') content

addToHistory :: FilePath -> [Entry] -> IO ()
addToHistory path = LBS.appendFile path . foldMap ((<> "\n") . encode)

-- | Add state, history and notes to the groups of a hub status. Groups that
-- failed again after they had gone come first, then the open ones.
annotate :: [Entry] -> Value -> Value
annotate entries = \case
  Object status -> Object $ KeyMap.mapWithKey (\name -> if name `elem` ["breaks", "breaks_with_unknown_reason"] then groups else id) status
  other -> other
  where
  byGroup = Map.fromListWith (flip (<>)) [ (e.group, [e]) | e <- entries ]
  groups = \case
    Array gs -> toJSON $ map snd $ sortOn fst [ withHistory g | g <- foldr (:) [] gs ]
    other -> other
  withHistory = \case
    Object g ->
      let mine = fromMaybe [] $ text "group" g >>= (`Map.lookup` byGroup)
          states = [ e | e@StateSet {} <- mine ]
          latest = listToMaybe (reverse states)
          again = or [ e.state /= Open && (number "reports" g > e.reports || number "hits" g > e.hits) | Just e <- [latest] ]
          state = if again then Open else maybe Open (.state) latest
          added = [ ("state", toJSON state), ("failed_again", toJSON again), ("history", toJSON states)
                  , ("notes", toJSON [ e | e@Note {} <- mine ]), ("linked", toJSON (latest >>= (.linked))) ]
      in ((not again, state), Object (KeyMap.fromList added <> g))
    other -> ((True, Open), other)
  text name g = case KeyMap.lookup name g of { Just (String t) -> Just t; _ -> Nothing }
  number name g = case fromJSON <$> KeyMap.lookup name g of { Just (Success n) -> n; _ -> 0 :: Int }

-- | What a new hub starts with.
data CarriedOver = CarriedOver
  { records :: [LogRecord]
  , entries :: [Entry]
  }

-- | Make the log of a new hub from that of the old one. Breaks go along with
-- their counts, but coverage does not: it says nothing about another build.
carryOver
  :: Text            -- ^ Name of the new hub
  -> BuildReference
  -> Text            -- ^ Commit
  -> Double          -- ^ Time
  -> Map Text (Either Text BreakReplay)
                     -- ^ By 'breakId', what replaying it on the new build gave
  -> [LogRecord]
  -> CarriedOver
carryOver hubId build commit now replays old = CarriedOver
  { records = LogHub hubId : LogReference build : filter isBreak old <> map LogBreak new
  , entries = judged <> [ came b from | (b, from) <- turned ] }
  where
  isBreak = \case LogBreak {} -> True; LogHits {} -> True; LogMinimized {} -> True; _ -> False
  before = foldl (flip applyRecord) (emptyHub hubId) old
  reported = Map.fromListWith (flip (<>)) [ (ident, [stored]) | LogBreak { stored } <- old
                                          , Just ident <- [Map.lookup stored.break'.breakId before.breakIds] ]
  (judged, turned) = foldMap judge (Map.toList before.breaks)
  new = [ stored | (stored, _) <- turned ]
  groupOf b = groupId (breakKey b.handler b.reason b.breakId)

  judge (ident, g) =
    let results = [ (s, r) | s <- Map.findWithDefault [] ident reported
                           , Just r <- [Map.lookup s.break'.breakId replays] ]
        done = [ (s, r) | (s, Right r) <- results ]
        failures = [ (s, f) | (s, r) <- done, Just f <- [r.failure] ]
        set state detail linked = StateSet
          { group = ident, state, detail, linked, reports = g.reports, hits = sum g.hits, commit, at = now }
    in if | (s, _):_ <- [ x | x@(s, f) <- failures, same s.break' f ] ->
              ([set Open ("fails as before, break " <> T.take 16 s.break'.breakId) Nothing], [])
          | (s, f):_ <- failures ->
              let turnedInto = s { break' = s.break'
                    { breakId = T.drop 2 $ T.pack $ show $ keccak' $ encodeUtf8 $ s.break'.breakId <> " on " <> commit
                    , reason = f.reason, outcome = f.outcome, logs = f.logs, foundAt = now }
                    , run = "replay on " <> commit } :: StoredBreak
              in ( [set Changed ("the same calls fail with: " <> fromMaybe f.outcome f.reason) (Just (groupOf turnedInto.break'))]
                 , [(turnedInto, ident)] )
          | (_, r):_ <- done ->
              ([set NotReproduced (T.intercalate ", " [ending r, reaching r]) Nothing], [])
          | otherwise ->
              ([set Open ("not checked: " <> fromMaybe "no result" (listToMaybe [ why | (_, Left why) <- results ])) Nothing], [])

  same b f = case b.reason of
    Just _ -> groupOf b == groupId (breakKey b.handler f.reason b.breakId)
    Nothing -> f.reason == Nothing && f.outcome == b.outcome
  ending r | r.outcome == "no revert" = "the last call succeeds"
           | otherwise = "the last call ends without a failed assertion: " <> r.outcome
  reaching r = case r.reachedCheck of
    Just True -> "it still executes the line of the check"
    Just False -> "it does not get to the line of the check"
    Nothing -> "not known whether it gets to the check"

  came stored from = StateSet
    { group = groupOf stored.break', state = Open, detail = "came from " <> from, linked = Just from
    , reports = 0, hits = 0, commit, at = now }
