-- | What a campaign learns from besides coverage, and what its workers make of it. The key
-- @feedback@ of the config has each rule by itself. Without it all of them follow from
-- @contractInteractions@ and @fairCorpus@, as in version 5.0, see 'feedbackFromLegacy'.
module Echidna.Types.Feedback where

import Control.Monad (when)
import Data.Aeson (FromJSON(..), Value(..), withObject, (.:!), (.:?), (.!=))
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.List (find, intercalate, partition)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Generics (Generic)

import Echidna.Types.Core (CoreKind(..), isMedusish)

-- * The config

-- | What happens to the pool of states when a campaign has found nothing for long
data EpochRefreshMode
  = RefreshLegacy
    -- ^ As in 5.0: states, lanes and beginnings go
  | RefreshKeepWays
    -- ^ The beginnings stay, states and lanes go
  | RefreshRevive
    -- ^ The same, and a state that is too far away to begin at is made again, instead of
    -- passing its sequence over, see 'Echidna.Types.SavedState.reviveWithin'
  | RefreshPartial
    -- ^ The beginnings stay, and the states on the way to them. The lanes and all other states go
  | RefreshOff
  deriving (Eq, Show, Generic, Enum, Bounded)

-- | How an entry of the corpus is chosen
data CorpusSelectionMode
  = SelectHybrid
    -- ^ 85% by weight, 15% all alike. That of 5.0 with @contractInteractions@
  | SelectWeighted
    -- ^ By weight, as Echidna always did
  | SelectByRank
    -- ^ By the place in the order of the weights. With @fairCorpus@ medusish kinds take
    -- 'SelectUniform' in place of it
  | SelectUniform
    -- ^ All alike
  deriving (Eq, Show, Generic, Enum, Bounded)

-- | Whether the calls of foundry workers are looked at for more than coverage: for
-- interactions, lowest and highest values, and states where a test failed
data FoundryHooksMode
  = FoundryHooksDefault
    -- ^ As in 5.0: if there is a pool of states
  | FoundryHooksNever
    -- ^ Only what forge itself does, wherever the runs are played
  | FoundryHooksAlways
  deriving (Eq, Show, Generic, Enum, Bounded)

-- | The weight of a sequence in the corpus of another kind
data ShareWeightMode
  = ShareMaxPlusOne
    -- ^ As in 5.0: more than all others there
  | ShareMedian
    -- ^ The median. Where a test failed twice that, but not more than the heaviest entry
  deriving (Eq, Show, Generic, Enum, Bounded)

data FeedbackConf = FeedbackConf
  { storageExtrema     :: !Bool
    -- ^ Whether a new lowest or highest value of a storage slot counts as new
  , interactionNovelty :: !Bool
    -- ^ Whether the first call of a function with an active contract as argument counts as new
  , crossShareCoverage :: !Bool
    -- ^ Whether the deep kinds get sequences that found code which is new to all
  , swarmOnBreak       :: !Bool
    -- ^ Whether they get the sequence and the state where a test failed for the first time
  , frontierStarts     :: !Bool
    -- ^ Whether one in five sequences of a deep worker begins in one of the two lanes
  , epochRefresh       :: !EpochRefreshMode
  , epochRefreshSeqs   :: !(Maybe Int)
    -- ^ After so many sequences of all workers together that found nothing. Runs of foundry
    -- workers that stay in Rust do not count. Nothing: after 900 seconds of the monotonic clock
  , corpusSelection    :: !CorpusSelectionMode
  , repeatMutation     :: !Bool
    -- ^ Whether the mutators can repeat a call, and splice and interleave more often
  , freshShareCap      :: !(Maybe Double)
    -- ^ The highest share of sequences without calls of the corpus, for kinds that are not
    -- medusish. Nothing: no limit
  , foundryHooks       :: !FoundryHooksMode
  , shareWeight        :: !ShareWeightMode
  } deriving (Eq, Show, Generic)

-- | The rules of version 5.0 for these values of @contractInteractions@ and @fairCorpus@
feedbackFromLegacy :: Bool -> Bool -> FeedbackConf
feedbackFromLegacy contractInteractions fairCorpus = FeedbackConf
  { storageExtrema     = contractInteractions
  , interactionNovelty = contractInteractions
  , crossShareCoverage = contractInteractions
  , swarmOnBreak       = contractInteractions
  , frontierStarts     = contractInteractions
  , epochRefresh       = if contractInteractions then RefreshLegacy else RefreshOff
  , epochRefreshSeqs   = Nothing
  , corpusSelection
  , repeatMutation     = contractInteractions
  , freshShareCap      = if contractInteractions then Just 0.10 else Nothing
  , foundryHooks       = FoundryHooksDefault
  , shareWeight        = ShareMaxPlusOne
  }
  where
  corpusSelection
    | fairCorpus = SelectByRank
    | contractInteractions = SelectHybrid
    | otherwise = SelectWeighted

defaultFeedbackConf :: FeedbackConf
defaultFeedbackConf = feedbackFromLegacy True False

instance FromJSON FeedbackConf where
  parseJSON = parseFeedbackWith True False

-- | The rules of version 5.0 for @contractInteractions@ and @fairCorpus@, but those that are
-- named here as they are given
parseFeedbackWith :: Bool -> Bool -> Value -> Parser FeedbackConf
parseFeedbackWith contractInteractions fairCorpus = withObject "feedback" $ \o ->
  -- a name with a mistake in it would else be a run without the rule
  case filter (`notElem` feedbackKeys) (KeyMap.keys o) of
    unknown : _ -> fail $ "feedback: unknown key " <> Key.toString unknown <> ", known are "
      <> intercalate ", " (Key.toString <$> feedbackKeys)
    [] -> do
      storageExtrema     <- o .:? "storageExtrema"     .!= preset.storageExtrema
      interactionNovelty <- o .:? "interactionNovelty" .!= preset.interactionNovelty
      crossShareCoverage <- o .:? "crossShareCoverage" .!= preset.crossShareCoverage
      swarmOnBreak       <- o .:? "swarmOnBreak"       .!= preset.swarmOnBreak
      frontierStarts     <- o .:? "frontierStarts"     .!= preset.frontierStarts
      epochRefresh       <- o .:? "epochRefresh"       .!= preset.epochRefresh
      -- null is an answer for these two, not the same as no key
      epochRefreshSeqs   <- o .:! "epochRefreshSeqs"   .!= preset.epochRefreshSeqs
      corpusSelection    <- o .:? "corpusSelection"    .!= preset.corpusSelection
      repeatMutation     <- o .:? "repeatMutation"     .!= preset.repeatMutation
      freshShareCap      <- o .:! "freshShareCap"      .!= preset.freshShareCap
      foundryHooks       <- o .:? "foundryHooks"       .!= preset.foundryHooks
      shareWeight        <- o .:? "shareWeight"        .!= preset.shareWeight
      when (any (< 1) epochRefreshSeqs) $ fail "feedback.epochRefreshSeqs: a number from 1, or null"
      when (any (\cap -> cap < 0 || cap > 1) freshShareCap) $ fail "feedback.freshShareCap: a number from 0 to 1, or null"
      pure FeedbackConf
        { storageExtrema, interactionNovelty, crossShareCoverage, swarmOnBreak, frontierStarts, epochRefresh
        , epochRefreshSeqs, corpusSelection, repeatMutation, freshShareCap, foundryHooks, shareWeight }
  where
  preset = feedbackFromLegacy contractInteractions fairCorpus

feedbackKeys :: [Key]
feedbackKeys =
  [ "storageExtrema", "interactionNovelty", "crossShareCoverage", "swarmOnBreak", "frontierStarts", "epochRefresh"
  , "epochRefreshSeqs", "corpusSelection", "repeatMutation", "freshShareCap", "foundryHooks", "shareWeight" ]

instance FromJSON EpochRefreshMode where
  parseJSON = \case
    -- YAML reads a bare off as false
    Bool False -> pure RefreshOff
    value -> oneOf "epochRefresh" nameOfRefresh value

instance FromJSON CorpusSelectionMode where
  parseJSON = oneOf "corpusSelection" nameOfSelection

instance FromJSON FoundryHooksMode where
  parseJSON = oneOf "foundryHooks" nameOfHooks

instance FromJSON ShareWeightMode where
  parseJSON = oneOf "shareWeight" nameOfShareWeight

-- | The value with this name
oneOf :: (Enum a, Bounded a) => String -> (a -> Text) -> Value -> Parser a
oneOf key nameOfValue given = case given of
  String name | Just value <- find ((== name) . nameOfValue) values -> pure value
              | otherwise -> wrong $ ", not " <> T.unpack name
  _ -> wrong ""
  where
  values = [minBound ..]
  wrong what = fail $ "feedback." <> key <> ": one of " <> intercalate ", " (T.unpack . nameOfValue <$> values) <> what

nameOfRefresh :: EpochRefreshMode -> Text
nameOfRefresh = \case
  RefreshLegacy   -> "legacy"
  RefreshKeepWays -> "keepWays"
  RefreshRevive   -> "revive"
  RefreshPartial  -> "partial"
  RefreshOff      -> "off"

nameOfSelection :: CorpusSelectionMode -> Text
nameOfSelection = \case
  SelectHybrid   -> "hybrid"
  SelectWeighted -> "weighted"
  SelectByRank   -> "rank"
  SelectUniform  -> "uniform"

nameOfHooks :: FoundryHooksMode -> Text
nameOfHooks = \case
  FoundryHooksDefault -> "default"
  FoundryHooksNever   -> "never"
  FoundryHooksAlways  -> "always"

nameOfShareWeight :: ShareWeightMode -> Text
nameOfShareWeight = \case
  ShareMaxPlusOne -> "maxPlusOne"
  ShareMedian     -> "median"

-- | All of it in one line, for the start of a campaign
ppFeedbackSummary :: FeedbackConf -> String
ppFeedbackSummary feedback = "feedback: " <> intercalate "; "
  [ "on " <> names on
  , "off " <> names off
  , "epochRefresh " <> T.unpack (nameOfRefresh feedback.epochRefresh) <> after
  , "corpusSelection " <> T.unpack (nameOfSelection feedback.corpusSelection)
  , "freshShareCap " <> maybe "none" show feedback.freshShareCap
  , "foundryHooks " <> T.unpack (nameOfHooks feedback.foundryHooks)
  , "shareWeight " <> T.unpack (nameOfShareWeight feedback.shareWeight)
  ]
  where
  (on, off) = partition snd
    [ ("storageExtrema", feedback.storageExtrema), ("interactionNovelty", feedback.interactionNovelty)
    , ("crossShareCoverage", feedback.crossShareCoverage), ("swarmOnBreak", feedback.swarmOnBreak)
    , ("frontierStarts", feedback.frontierStarts), ("repeatMutation", feedback.repeatMutation) ]
  names rules = if null rules then "none" else intercalate ", " (fst <$> rules)
  after | feedback.epochRefresh == RefreshOff = ""
        | otherwise = " after " <> maybe "900s" (\n -> show n <> " sequences") feedback.epochRefreshSeqs

-- * What a kind of worker makes of it

-- | The rules of 'FeedbackConf' as they are for one kind of worker
data Strategy = Strategy
  { selectMode     :: !CorpusSelectionMode
    -- ^ How a worker chooses where to begin, and a medusish one the entries it takes calls from
  , mutatorSelect  :: !CorpusSelectionMode
    -- ^ How the mutators of Echidna choose entries. In 5.0 that is another one than
    -- 'selectMode' for a medusish worker with @fairCorpus@ and without @medusaStrategies@
  , mutationConsts :: ![Int]
    -- ^ The four @mutConsts@. Those that stand in the config file are never changed
  , medusaRepeat   :: !Bool
    -- ^ 'repeatMutation' for the strategies of Medusa. In 5.0 @fairCorpus@ turns it off there,
    -- but not for the mutators of Echidna
  , freshShareCap  :: !(Maybe Double)
  , useFrontier    :: !Bool
  , allowHooks     :: !Bool
    -- ^ See 'allowHooksFor'
  , refreshMode    :: !EpochRefreshMode
  } deriving (Eq, Show)

resolveStrategy
  :: FeedbackConf
  -> Bool -- ^ @fairCorpus@
  -> Bool -- ^ Whether @mutConsts@ stands in the config file
  -> [Int] -- ^ @mutConsts@
  -> Bool -- ^ Whether there is a pool of states
  -> CoreKind
  -> Strategy
resolveStrategy feedback fairCorpus explicitMutConsts mutConsts hasStarts kind = Strategy
  { selectMode     = if fair && isMedusish kind then SelectUniform else feedback.corpusSelection
  , mutatorSelect  = feedback.corpusSelection
  , mutationConsts = if feedback.repeatMutation && not explicitMutConsts then spliceMore mutConsts else mutConsts
  , medusaRepeat   = feedback.repeatMutation && not fair
  , freshShareCap  = if isMedusish kind then Nothing else feedback.freshShareCap
  , useFrontier    = feedback.frontierStarts
  , allowHooks     = allowHooksFor feedback hasStarts kind
  , refreshMode    = feedback.epochRefresh
  }
  where
  -- another selection than that of fairCorpus can only come from the key feedback
  fair = fairCorpus && feedback.corpusSelection == SelectByRank
  -- the last one is for splicing and interleaving
  spliceMore = \case
    [c1, c2, c3, c4] -> [c1, c2, c3, max 75 c4]
    other -> other

-- | Whether the calls of this kind of worker are looked at for more than coverage
allowHooksFor
  :: FeedbackConf
  -> Bool -- ^ Whether there is a pool of states
  -> CoreKind
  -> Bool
allowHooksFor feedback hasStarts = \case
  Foundry -> case feedback.foundryHooks of
    FoundryHooksDefault -> hasStarts
    FoundryHooksNever   -> False
    FoundryHooksAlways  -> True
  _ -> True
