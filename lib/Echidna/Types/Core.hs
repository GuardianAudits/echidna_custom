-- | The kinds of fuzz worker, and the rules in which they differ. An 'Echidna'
-- worker is what Echidna always had. An 'EchidnaDeep' worker is the same, but begins
-- its sequences at states that kept sequences of all kinds left. A 'Medusish' worker chooses its calls,
-- keeps its corpus and says what is new by the rules of Medusa
-- (github.com/crytic/medusa, at commit 34c4a2d; its files are named in comments).
-- Medusa is by Trail of Bits and its contributors, under the AGPL-3.0 like Echidna.
-- For a 'Foundry' worker the invariant fuzzer of Foundry chooses the calls. That
-- is Rust code with a corpus, a dictionary and rules of its own.
module Echidna.Types.Core where

import Control.Monad (foldM)
import Data.Aeson (FromJSON(..), withText)
import Data.Char (toLower)
import Data.List (intercalate, nub)
import Data.List.Split (splitPlaces)
import Data.Map qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

data CoreKind = Echidna | EchidnaDeep | Medusish | MedusishDeep | Foundry
  deriving (Eq, Ord, Show, Enum, Bounded)

instance FromJSON CoreKind where
  parseJSON = withText "kind of worker" $ \name ->
    case lookup (T.unpack name) [ (nameOf kind, kind) | kind <- [minBound ..] ] of
      Just kind -> pure kind
      Nothing -> fail $ "cores: unknown kind of worker " <> show name <> ", known are "
        <> intercalate ", " (nameOf <$> [minBound ..])

-- | The kind of a fuzz worker: the list of the config file, again and again.
coreOf :: [CoreKind] -> Int -> CoreKind
coreOf [] _ = Echidna
coreOf kinds worker = case drop (worker `mod` length kinds) kinds of
  kind : _ -> kind
  [] -> Echidna

-- | The number of a worker among those of its kind. With one kind it is that among all.
placeOf :: [CoreKind] -> Int -> Int
placeOf kinds worker = length [ w | w <- [0 .. worker - 1], coreOf kinds w == coreOf kinds worker ]

-- | The kinds that a campaign has, each once.
kindsIn :: [CoreKind] -> [CoreKind]
kindsIn [] = [Echidna]
kindsIn kinds = nub kinds

nameOf :: CoreKind -> String
nameOf = \case
  EchidnaDeep -> "echidna-deep"
  MedusishDeep -> "medusish-deep"
  kind -> toLower <$> show kind

-- | Whether sequences of this kind can begin at a state that another one left. All
-- calls from setUp on are up to five times 'seqLen' then, which takes hevm long.
startsLater :: CoreKind -> Bool
startsLater kind = isDeep kind || kind == Foundry

-- | Whether its sequences begin at states of the pool that all workers fill, see
-- 'Echidna.Agent.Fuzzer.chooseStart'. Else such a kind is like the one without "deep" in its name.
isDeep :: CoreKind -> Bool
isDeep = (`elem` [EchidnaDeep, MedusishDeep])

-- | Whether it goes by the rules of Medusa.
isMedusish :: CoreKind -> Bool
isMedusish = (`elem` [Medusish, MedusishDeep])

-- | What each worker of these kinds replays at the start. The workers of one
-- kind have all sequences between them, so every kind makes its corpus from
-- all of them, which its workers share. But each foundry worker gets all: their cores deal them out
-- among themselves, and every core learns from each.
splitAmong :: [CoreKind] -> [a] -> [[a]]
splitAmong kinds sequences = Map.elems $ Map.fromList $ concat
  [ zip workers $ if kind == Foundry then repeat sequences else evenly (length workers) ++ repeat []
  | kind <- nub kinds
  , let workers = [ worker | (worker, k) <- zip [0 :: Int ..] kinds, k == kind ]
  ]
  where
  evenly n =
    let (size, larger) = length sequences `divMod` n
    in splitPlaces (replicate larger (size + 1) <> replicate (n - larger) size) sequences

-- | When a call is chosen: all of a sequence before the first one runs, or
-- each right before it runs, so that it can use what the calls before it returned.
data Decide = SequenceFirst | CallByCall
  deriving (Eq, Show)

-- | What of a sequence goes into the corpus: all calls once, at its end, or
-- after each call that found something the calls up to it.
data Keep = AllCalls | UpToFinding
  deriving (Eq, Show)

-- | When a call has found something new: by one of two rules for what the kind
-- of the worker did not have yet, or when no worker of any kind covered it.
data NewRule = EchidnaNew | MedusaNew | NewToAll
  deriving (Eq, Show)

-- | How long a learned value stays in the dictionary: until there are too many
-- of its type, or until the end of the sequence that learned it.
data ValuesLive = Latest | OneSequence
  deriving (Eq, Show)

-- | How the value of an argument is made.
data ValueRule = EchidnaValues | MedusaValues
  deriving (Eq, Show)

-- | How a sequence is put together from the corpus and fresh calls.
data Build = EchidnaMutators | MedusaStrategies
  deriving (Eq, Show)

-- | Which function a fresh call is of: any with the same chance, or by the
-- groups of 'MedusaFunctions'.
data Choose = AllAlike | MedusaChoice
  deriving (Eq, Show)

data Rules = Rules
  { decide      :: !Decide
  , keep        :: !Keep
  , newRule     :: !NewRule
  , valuesLive  :: !ValuesLive
  , learnEvents :: !Bool
    -- ^ Whether values of events go into the dictionary, not only returned ones
  , values      :: !ValueRule
  , arithmetic  :: !Bool
    -- ^ Whether 'MedusaValues' may change an integer by a step of arithmetic
  , freshShare  :: !Double
    -- ^ The share of sequences that take no call from the corpus
  , build       :: !Build
  , choose      :: !Choose
  , invariants  :: !(Maybe Int)
    -- ^ With a number the invariants, see 'invariantsOf', are asked after every
    -- so many calls of a sequence and after its last one. With 0 only then.
  , endAtFailure :: !Bool
    -- ^ Whether a sequence ends with the call after which a test failed that
    -- had not failed before for a worker of this kind
  , pruneEvery  :: !(Maybe Int)
    -- ^ After how many minutes, again and again, sequences leave the corpus that
    -- the others make needless, see "Echidna.Prune"
  , storedShare :: !Double
    -- ^ The share of new calls that get a value which stands in the storage, see
    -- 'Echidna.Execution.withStoredValue'. Neither Echidna nor Medusa has this.
  , storedInStructs :: !Bool
    -- ^ Whether such a value also goes into fields of structs and into dynamic arrays, see
    -- 'Echidna.Execution.injectStoredValue'. Only 'isDeep' kinds can have it, by the config
  , storedByWriteKind :: !Bool
    -- ^ Whether a slot that is overwritten counts for more than one that was zero before.
    -- The same kinds can have it
  , addressShare :: !(Maybe Float)
    -- ^ With 'EchidnaValues' the least share of address arguments that take a known address,
    -- if it is not that of all types, @dictFreq@
  } deriving (Eq, Show)

rulesOf :: CoreKind -> Rules
rulesOf Echidna = Rules
  { decide = SequenceFirst
  , keep = AllCalls
  , newRule = EchidnaNew
  , valuesLive = Latest
  , learnEvents = True
  , values = EchidnaValues
  , arithmetic = False
  , freshShare = 0
  , build = EchidnaMutators
  , choose = AllAlike
  , invariants = Nothing
  , endAtFailure = False
  , pruneEvery = Nothing
  , storedShare = 0
  , storedInStructs = False
  , storedByWriteKind = False
  , addressShare = Nothing
  }
-- Without a share of its own it would only begin where its own sequences did, never at
-- what the other kinds left. An unknown address mostly ends a call at once: three in four
-- arguments get a known one, a guess
rulesOf EchidnaDeep = (rulesOf Echidna) { freshShare = (rulesOf Medusish).freshShare, storedShare = storedShareOfDeep, addressShare = Just 0.75 }
rulesOf Medusish = Rules
  { decide = CallByCall       -- fuzzing/fuzzer_worker_sequence_generator.go:239-277
  , keep = UpToFinding        -- fuzzing/fuzzer_worker.go:382, fuzzing/corpus/corpus.go:372-415
  , newRule = MedusaNew       -- fuzzing/coverage/coverage_tracer.go:129-273
  , valuesLive = OneSequence  -- fuzzing/fuzzer_worker.go:328-338
  , learnEvents = False       -- fuzzing/fuzzer_worker.go:375-378, only returned values
  , values = MedusaValues     -- fuzzing/valuegeneration/generator_mutational.go:149-189
  , arithmetic = True         -- fuzzing/valuegeneration/generator_mutational.go:116-145
  , freshShare = 0.3          -- fuzzing/fuzzer.go:916
  , build = MedusaStrategies  -- fuzzing/fuzzer_worker_sequence_generator.go:376-480
  , choose = MedusaChoice     -- fuzzing/fuzzer_worker_sequence_generator.go:282-304
  , invariants = Just 1       -- fuzzing/test_case_property_provider.go:265-298
  , endAtFailure = True       -- fuzzing/fuzzer_worker.go:409
  , pruneEvery = Just 5       -- fuzzing/config/config_defaults.go:48
  , storedShare = 0
  , storedInStructs = False
  , storedByWriteKind = False
  , addressShare = Nothing    -- its values have a share of their own, 'Echidna.ABI.medusaValue'
  }
-- The corpus has only the calls after a start. The pruner runs them after setUp, where
-- most reach nothing, and would throw them away.
rulesOf MedusishDeep = (rulesOf Medusish) { pruneEvery = Nothing, storedShare = storedShareOfDeep }
-- What the core learns from a call never gets here. A sequence that is kept here
-- is one for the corpus folder, so it has to have something that no file has.
rulesOf Foundry = (rulesOf Echidna)
  { decide = CallByCall
  , newRule = NewToAll
  , invariants = Just 1       -- crates/config/src/invariant.rs, check_interval
  }

-- | A worker that begins at a state of the pool knows nothing of the numbers in it, and
-- some calls need exactly one of them. The share is a guess, not a measurement.
storedShareOfDeep :: Double
storedShareOfDeep = 0.25

-- | The names for `switchesOff`. Each sets one rule back to that of an
-- 'Echidna' worker, to measure what the rule is worth.
switches :: [(Text, Rules -> Rules)]
switches =
  [ ("callByCall",       \rules -> rules { decide = echidna.decide })
  , ("upToFinding",      \rules -> rules { keep = echidna.keep })
  , ("medusaNew",        \rules -> rules { newRule = echidna.newRule })
  , ("oneSequence",      \rules -> rules { valuesLive = echidna.valuesLive })
  , ("noEvents",         \rules -> rules { learnEvents = echidna.learnEvents })
  , ("medusaValues",     \rules -> rules { values = echidna.values })
  , ("arithmetic",       \rules -> rules { arithmetic = echidna.arithmetic })
  , ("freshShare",       \rules -> rules { freshShare = echidna.freshShare })
  , ("medusaStrategies", \rules -> rules { build = echidna.build })
    -- together, for a function has to be either chosen or asked
  , ("medusaFunctions",  \rules -> rules { choose = echidna.choose, invariants = echidna.invariants })
  , ("endAtFailure",     \rules -> rules { endAtFailure = echidna.endAtFailure })
  , ("prune",            \rules -> rules { pruneEvery = echidna.pruneEvery })
  ]
  where echidna = rulesOf Echidna

-- | The rules without these, or what is wrong with the names.
switchesOff :: [Text] -> Rules -> Either String Rules
switchesOff names rules = foldM switchOff rules names
  where
  switchOff before name = case lookup name switches of
    Just off -> Right (off before)
    Nothing -> Left $ "switchesOff: unknown rule " <> show name <> ", known are "
      <> intercalate ", " (T.unpack . fst <$> switches)

-- | Where the runs of foundry workers are played, for @foundryRuns@
data FoundryRuns
  = WholeRuns  -- ^ many at a time in Rust, see "Echidna.FoundryRuns"
  | StepByStep -- ^ each call comes to Haskell
  | BothWays   -- ^ both, and what they say is compared
  deriving (Show, Eq)

-- | How much the dictionary of a foundry worker holds. Nothing: the limit of Foundry.
data DictionaryLimits = DictionaryLimits
  { values    :: Maybe Int
  , addresses :: Maybe Int
  , literals  :: Maybe Int
  } deriving (Show, Eq)

-- | How many of the foundry workers do something, for 'foundrySavedStates'
data HowMany
  = SoManyWorkers Int
  | ShareOfWorkers Rational -- ^ rounded up, 1 for all
  deriving (Show, Eq)
