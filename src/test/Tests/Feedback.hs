-- | The rules of the key @feedback@, see "Echidna.Types.Feedback" and "Echidna.Feedback". Most of
-- them are pure here: no contract runs.
module Tests.Feedback (feedbackTests) where

import Control.Concurrent (killThread)
import Control.Monad (forM_, when)
import Control.Monad.ST (stToIO)
import Data.ByteString.Char8 qualified as BS8
import Data.IORef (readIORef)
import Data.List (foldl', isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Set qualified as Set
import Data.Yaml qualified as Y
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import EVM.ABI (AbiValue(..))
import EVM.Types (Addr)

import Common (emptyEnv, overrideQuiet, runContract)
import Echidna.Config (checkCores, checkDeterministic, defaultConfig, parseConfig)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Exec (initialVM)
import Echidna.Execution (computeShareWeight, maxInteractionsPerFn, maxSeenInteractions, stepInteraction)
import Echidna.Feedback (ShareChannel(..), shareTargetsFor)
import Echidna.Prune (startPruning)
import Echidna.Shorten (withThreads)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), defaultDeterministicRefreshSeqs, getNFuzzWorkers, initialWorkerState, ppCampaignFeedback, strategyFor)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..), corpusFor, strategyOf)
import Echidna.Types.Core (CoreKind(..), FoundryRuns(..), isMedusish)
import Echidna.Types.Corpus (Corpus, clearWays, corpusAtSetUp, corpusEntries, corpusFromList, corpusFromState, corpusNeededStates, corpusSize, emptyCorpus, insertCorpus)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Feedback
  ( CorpusSelectionMode(..), EpochRefreshMode(..), FeedbackConf(..), FoundryHooksMode(..), ShareWeightMode(..), Strategy(..)
  , allowHooksFor, defaultFeedbackConf, feedbackFromLegacy, ppFeedbackSummary, resolveStrategy )
import Echidna.Types.SavedState
  ( Beginning(..), FrontierLane(..), Link(..), Revival(..), SavedState(..), StartPool(..), addStateWith, emptyPool, nearest, ofNoPool
  , refreshPoolPartial, reviveState, reviveWithin, stepRefresh )
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), didFail)
import Echidna.Types.Tx (Tx, basicTx, maxGasPerBlock)
import Echidna.Types.Worker (WorkerType(..))
import Echidna.UI.Report (crossShares, ppUsedStarts)
import Tests.Cores (prepare)

feedbackTests :: TestTree
feedbackTests = testGroup "Feedback"
  [ configTests, strategyTests, shareTests, weightTests, refreshTests, revivalTests, interactionTests, reportTests, deterministicTests ]

-- * The config

configTests :: TestTree
configTests = testGroup "Config"
  [ testCase "without the key it is that of 5.0" $ do
      defaultFeedbackConf @?= FeedbackConf
        { storageExtrema = True, interactionNovelty = True, crossShareCoverage = True, swarmOnBreak = True
        , frontierStarts = True, epochRefresh = RefreshLegacy, epochRefreshSeqs = Nothing, corpusSelection = SelectHybrid
        , repeatMutation = True, freshShareCap = Just 0.10, foundryHooks = FoundryHooksDefault, shareWeight = ShareMaxPlusOne }
      defaultConfig.campaignConf.feedback @?= defaultFeedbackConf
      forM_ ["feedback: null", "feedback: {}", "contractInteractions: true"] $ \yaml ->
        feedbackOf yaml >>= (@?= defaultFeedbackConf)

  , testCase "default.yaml has the defaults" $ do
      file <- (.econfig.campaignConf) <$> parseConfig "basic/default.yaml"
      file.feedback @?= defaultFeedbackConf
      file.shrinkTimeout @?= defaultConfig.campaignConf.shrinkTimeout
      file.deterministic @?= defaultConfig.campaignConf.deterministic
      -- what the workers make of it, with the mutConsts of the file
      forM_ [ (starts, kind) | starts <- [False, True], kind <- [minBound .. maxBound] ] $ \(starts, kind) ->
        strategyFor file starts kind @?= strategyFor defaultConfig.campaignConf starts kind

  , testCase "contractInteractions: false turns all of it off" $ do
      off <- feedbackOf "contractInteractions: false"
      off @?= FeedbackConf
        { storageExtrema = False, interactionNovelty = False, crossShareCoverage = False, swarmOnBreak = False
        , frontierStarts = False, epochRefresh = RefreshOff, epochRefreshSeqs = Nothing, corpusSelection = SelectWeighted
        , repeatMutation = False, freshShareCap = Nothing, foundryHooks = FoundryHooksDefault, shareWeight = ShareMaxPlusOne }

  , testCase "fairCorpus changes only how entries are chosen" $
      forM_ [True, False] $ \inter -> do
        fair <- feedbackOf $ "fairCorpus: true\ncontractInteractions: " <> if inter then "true" else "false"
        fair @?= ((feedbackFromLegacy inter False) { corpusSelection = SelectByRank } :: FeedbackConf)

  , testCase "a key changes one rule and leaves the others" $ do
      some <- feedbackOf "feedback:\n  storageExtrema: false\n  epochRefresh: partial\n  epochRefreshSeqs: 5000\n  shareWeight: median"
      some @?= (defaultFeedbackConf
        { storageExtrema = False, epochRefresh = RefreshPartial, epochRefreshSeqs = Just 5000, shareWeight = ShareMedian } :: FeedbackConf)
      -- also where the others are off
      one <- feedbackOf "contractInteractions: false\nfeedback:\n  swarmOnBreak: true\n  foundryHooks: never"
      one @?= ((feedbackFromLegacy False False) { swarmOnBreak = True, foundryHooks = FoundryHooksNever } :: FeedbackConf)

  , testCase "the names of the values" $ do
      forM_ [("legacy", RefreshLegacy), ("keepWays", RefreshKeepWays), ("revive", RefreshRevive), ("partial", RefreshPartial), ("off", RefreshOff), ("\"off\"", RefreshOff)] $ \(name, mode) ->
        feedbackOf ("feedback:\n  epochRefresh: " <> name) >>= \conf -> conf.epochRefresh @?= mode
      forM_ [("hybrid", SelectHybrid), ("weighted", SelectWeighted), ("rank", SelectByRank), ("uniform", SelectUniform)] $ \(name, mode) ->
        feedbackOf ("feedback:\n  corpusSelection: " <> name) >>= \conf -> conf.corpusSelection @?= mode
      forM_ [("default", FoundryHooksDefault), ("never", FoundryHooksNever), ("always", FoundryHooksAlways)] $ \(name, mode) ->
        feedbackOf ("feedback:\n  foundryHooks: " <> name) >>= \conf -> conf.foundryHooks @?= mode

  , testCase "null is no limit for the share of fresh sequences, and no key is the default" $ do
      feedbackOf "feedback:\n  freshShareCap: null" >>= \conf -> conf.freshShareCap @?= Nothing
      feedbackOf "feedback:\n  repeatMutation: true" >>= \conf -> conf.freshShareCap @?= Just 0.10
      feedbackOf "contractInteractions: false\nfeedback:\n  freshShareCap: 0.3" >>= \conf -> conf.freshShareCap @?= Just 0.3

  , testCase "mistakes are refused" $ do
      wrong "feedback:\n  storageExtremas: true" "feedback: unknown key storageExtremas, known are storageExtrema,"
      wrong "feedback:\n  epochRefresh: never" "feedback.epochRefresh: one of legacy, keepWays, revive, partial, off, not never"
      wrong "feedback:\n  epochRefresh: true" "feedback.epochRefresh: one of"
      wrong "feedback:\n  corpusSelection: 3" "feedback.corpusSelection: one of"
      wrong "feedback:\n  epochRefreshSeqs: 0" "feedback.epochRefreshSeqs: a number from 1"
      wrong "feedback:\n  freshShareCap: 1.5" "feedback.freshShareCap: a number from 0 to 1"
      wrong "feedback: true" "feedback"

  , testCase "shrinkTimeout in seconds, 0 and null for none" $ do
      forM_ [("", Just 120), ("shrinkTimeout: 7", Just 7), ("shrinkTimeout: 0", Nothing), ("shrinkTimeout: null", Nothing)] $ \(yaml, wanted) ->
        campaign yaml >>= \conf -> conf.shrinkTimeout @?= wanted
      wrong "shrinkTimeout: -1" "shrinkTimeout: a number of seconds"

  , testCase "the summary is one line and names what differs" $ do
      let changed = defaultFeedbackConf { swarmOnBreak = False, epochRefresh = RefreshRevive, epochRefreshSeqs = Just 900 } :: FeedbackConf
      forM_ [defaultFeedbackConf, changed] $ \conf -> length (lines $ ppFeedbackSummary conf) @?= 1
      forM_ ["off none", "epochRefresh legacy after 900s", "corpusSelection hybrid"] $ has (ppFeedbackSummary defaultFeedbackConf)
      forM_ ["off swarmOnBreak", "epochRefresh revive after 900 sequences"] $ has (ppFeedbackSummary changed)

  , testCase "the line at the start says which mutConsts are in use, and why" $ do
      has (ppCampaignFeedback defaultConfig.campaignConf) "; mutConsts [1,1,1,75] (raised)"
      has (ppCampaignFeedback defaultConfig.campaignConf) $ ppFeedbackSummary defaultFeedbackConf
      forM_ [ ("", "[1,1,1,75] (raised)"), ("mutConsts: [1, 1, 1, 1]", "[1,1,1,1] (explicit)")
            , ("mutConsts: [1, 1, 1, 75]", "[1,1,1,75] (explicit)"), ("feedback:\n  repeatMutation: false", "[1,1,1,1] (default)") ] $
        \(yaml, wanted) -> campaign yaml >>= \conf -> do
          has (ppCampaignFeedback conf) $ "; mutConsts " <> wanted
          length (lines $ ppCampaignFeedback conf) @?= 1
  ]
  where
  has :: String -> String -> Assertion
  has text part = assertBool (part <> " is not in " <> text) $ part `isInfixOf` text

-- * For each kind of worker

strategyTests :: TestTree
strategyTests = testGroup "Strategy"
  [ testCase "without the key feedback it is what 5.0 did" $
      forM_ [ (inter, fair, starts, kind) | inter <- [True, False], fair <- [True, False], starts <- [True, False], kind <- [minBound ..] ] $
        \(inter, fair, starts, kind) ->
          resolveStrategy (feedbackFromLegacy inter fair) fair False [1, 2, 3, 4] starts kind @?= asIn50 inter fair starts kind

  , testCase "mutConsts that are given are never changed" $ do
      let consts feedback explicit given = (resolveStrategy feedback False explicit given True EchidnaDeep).mutationConsts
          without = defaultFeedbackConf { repeatMutation = False } :: FeedbackConf
      consts defaultFeedbackConf True [1, 1, 1, 1] @?= [1, 1, 1, 1]
      consts defaultFeedbackConf False [1, 1, 1, 1] @?= [1, 1, 1, 75]
      consts defaultFeedbackConf False [1, 1, 1, 100] @?= [1, 1, 1, 100]
      consts without False [1, 1, 1, 1] @?= [1, 1, 1, 1]

  , testCase "the config knows whether mutConsts are given" $
      forM_ [("", [1, 1, 1, 75]), ("mutConsts: null", [1, 1, 1, 75]), ("mutConsts: [1, 1, 1, 1]", [1, 1, 1, 1]), ("mutConsts: [5, 6, 7, 8]", [5, 6, 7, 8])] $
        \(yaml, wanted) -> campaign yaml >>= \conf -> (strategyFor conf True EchidnaDeep).mutationConsts @?= wanted

  , testCase "a selection that is given goes before fairCorpus" $
      forM_ [EchidnaDeep, MedusishDeep] $ \kind -> do
        let given = (feedbackFromLegacy True True) { corpusSelection = SelectWeighted } :: FeedbackConf
        (resolveStrategy given True False [1, 1, 1, 1] True kind).selectMode @?= SelectWeighted

  , testCase "hooks for foundry workers" $ do
      let hooks mode starts = allowHooksFor (defaultFeedbackConf { foundryHooks = mode } :: FeedbackConf) starts
      [ hooks FoundryHooksDefault starts Foundry | starts <- [True, False] ] @?= [True, False]
      [ hooks FoundryHooksNever starts Foundry | starts <- [True, False] ] @?= [False, False]
      [ hooks FoundryHooksAlways starts Foundry | starts <- [True, False] ] @?= [True, True]
      -- the other kinds always have them
      assertBool "a kind has none" $ and
        [ hooks mode starts kind | mode <- [minBound ..], starts <- [True, False], kind <- [minBound ..], kind /= Foundry ]

  , testCase "each kind has its strategy ready, that of the config" $ do
      let kinds = [minBound .. maxBound]
          feedback = (feedbackFromLegacy True True) { foundryHooks = FoundryHooksNever, epochRefresh = RefreshRevive } :: FeedbackConf
      -- with and without a pool of states
      forM_ [[], [EchidnaDeep]] $ \cores -> do
        env <- emptyEnv defaultConfig { campaignConf = defaultConfig.campaignConf { cores, fairCorpus = True, feedback } }
        isJust env.starts @?= not (null cores)
        Map.keys env.strategies @?= kinds
        forM_ kinds $ \kind -> do
          (kind, strategyOf env kind) @?= (kind, strategyFor env.cfg.campaignConf (isJust env.starts) kind)
          (strategyOf env kind).allowHooks @?= (kind /= Foundry)
  ]

-- | The conditions as they stood in 'Echidna.Agent.Fuzzer' and 'Echidna.Execution' in version
-- 5.0, for the 'mutConsts' 1, 2, 3, 4
asIn50 :: Bool -> Bool -> Bool -> CoreKind -> Strategy
asIn50 inter fair starts kind = Strategy
  { selectMode     = if fair && isMedusish kind then SelectUniform else if fair then SelectByRank else if inter then SelectHybrid else SelectWeighted
  , mutatorSelect  = if fair then SelectByRank else if inter then SelectHybrid else SelectWeighted
  , mutationConsts = if inter then [1, 2, 3, 75] else [1, 2, 3, 4]
  , medusaRepeat   = not fair && inter
  , freshShareCap  = if inter && not (isMedusish kind) then Just 0.10 else Nothing
  , useFrontier    = inter
  , allowHooks     = kind /= Foundry || starts
  , refreshMode    = if inter then RefreshLegacy else RefreshOff
  }

-- * Who gets a sequence

shareTests :: TestTree
shareTests = testGroup "Who gets a sequence"
  [ testCase "new coverage goes to the other deep kinds, also from workers without hooks" $
      forM_ [ (hooks, swarm, kind) | hooks <- [True, False], swarm <- [True, False], kind <- [minBound ..] ] $ \(hooks, swarm, kind) -> do
        let targets on = shareTargetsFor (defaultFeedbackConf { crossShareCoverage = on, swarmOnBreak = swarm } :: FeedbackConf) CrossCoverage kind hooks
        targets True @?= case kind of
          EchidnaDeep -> [MedusishDeep]
          MedusishDeep -> [EchidnaDeep]
          _ -> [EchidnaDeep, MedusishDeep]
        targets False @?= []

  , testCase "a failure goes to all deep kinds, but only from workers with hooks" $
      forM_ [ (cross, kind) | cross <- [True, False], kind <- [minBound ..] ] $ \(cross, kind) -> do
        let targets on = shareTargetsFor (defaultFeedbackConf { crossShareCoverage = cross, swarmOnBreak = on } :: FeedbackConf) BreakSwarm kind
        targets True True @?= [EchidnaDeep, MedusishDeep]
        [ targets on hooks | (on, hooks) <- [(True, False), (False, True), (False, False)] ] @?= [[], [], []]
  ]

-- * Weights of shared sequences

weightTests :: TestTree
weightTests = testGroup "Weight of a shared sequence"
  [ testCase "an empty corpus" $
      [ computeShareWeight mode broke emptyCorpus | mode <- [minBound ..], broke <- [True, False] ] @?= [1, 1, 1, 1]

  , testCase "one more than all, as in 5.0" $
      [ computeShareWeight ShareMaxPlusOne broke (corpusOf [3, 1, 40]) | broke <- [True, False] ] @?= [41, 41]

  , testCase "the median" $ do
      let median = computeShareWeight ShareMedian False . corpusOf
      median [7] @?= 7
      median [100, 1, 5] @?= 5
      median [100, 9, 1, 5] @?= 7

  , testCase "after a failure twice the median, but not more than the heaviest" $ do
      let broke = computeShareWeight ShareMedian True . corpusOf
      broke [10, 20, 30, 40, 1000] @?= 60
      broke [10, 20, 30] @?= 30
      broke [7] @?= 7

  , testCase "many shared sequences do not drive the median up" $ do
      let before = corpusOf [10, 20, 30, 40, 1000]
          added mode broke = take 20 $ drop 1 $ shares mode broke before
      map fst (added ShareMedian False) @?= replicate 20 30
      -- this is what it is for
      map fst (added ShareMaxPlusOne False) @?= [1001 .. 1020]

  , testCase "nor do many failures raise the highest weight" $
      forM_ [[1], [10, 20, 30], [10, 20, 30, 40, 1000]] $ \weights -> do
        let given = map fst $ drop 1 $ take 21 $ shares ShareMedian True $ corpusOf weights
        assertBool (show given) $ all (\weight -> weight >= 1 && weight <= maximum weights) given
  ]
  where
  corpusOf :: [Int] -> Corpus
  corpusOf weights = corpusFromList [ (weight, [call n]) | (n, weight) <- zip [1000 ..] weights ]
  -- the weight that each of the shared sequences got, with the corpus after it
  shares :: ShareWeightMode -> Bool -> Corpus -> [(Int, Corpus)]
  shares mode broke before = scanl share (0, before) [1 ..]
    where
    share (_, corpus) n =
      let weight = computeShareWeight mode broke corpus
      in (weight, insertCorpus weight [call n] [] corpus)

-- * Refresh of the pool

refreshTests :: TestTree
refreshTests = testGroup "Refresh"
  [ poolCase "the partial one keeps the states on the ways of the corpus" $ \pool -> do
      let fresh = refreshPoolPartial (corpusNeededStates $ begunIn pool) 1000 900 pool { staleSeqCount = 7 }
      (Map.keys pool.states, pool.frontier, pool.diverseFrontier) @?= ([1, 2, 3, 4], [1], [2])
      Map.keys fresh.states @?= [1, 2, 3]
      (fresh.frontier, fresh.diverseFrontier) @?= ([], [])
      fresh.clock @?= pool.clock + 1
      (fresh.staleSinceSec, fresh.milestonePts, fresh.epochCount, fresh.staleSeqCount) @?= (1000, 900, pool.epochCount + 1, 0)
      found fresh (wayOf 3 pool) @?= (Just 3, [])

  , poolCase "the partial one leaves nothing when no sequence began in the pool" $ \pool ->
      forM_ [emptyCorpus, corpusFromList [(1, [call 8])]] $ \corpus ->
        Map.keys (refreshPoolPartial (corpusNeededStates corpus) 1000 900 pool).states @?= []

  , poolCase "the legacy one clears the ways of the corpus, and its sequences stay" $ \pool -> do
      let corpus = begunIn pool
          sizes it = (corpusSize it, corpusSize (corpusAtSetUp it), corpusSize (corpusFromState 3 it))
      sizes corpus @?= (1, 0, 1)
      sizes (clearWays corpus) @?= (1, 1, 0)

  , poolCase "by the clock it comes after 900 seconds without progress" $ \pool -> do
      let step broke now points = stepRefresh RefreshLegacy unused Nothing broke now points pool { staleSinceSec = 100, milestonePts = 300 }
          (same, notYet) = step False 999 799
      notYet @?= Nothing
      (same.staleSinceSec, same.milestonePts, same.staleSeqCount, Map.size same.states) @?= (100, 300, 0, 4)
      let (fresh, epoch) = step False 1000 799
      epoch @?= Just (pool.epochCount + 1)
      (fresh.staleSinceSec, fresh.milestonePts, Map.size fresh.states) @?= (1000, 799, 0)
      -- a failure and 500 instructions are progress
      forM_ [(True, 300), (False, 800)] $ \(broke, points) -> do
        let (later, none) = step broke 5000 points
        none @?= Nothing
        (later.staleSinceSec, later.milestonePts, Map.size later.states) @?= (5000, points, 4)

  , testCase "the first look only notes where the campaign stands" $
      forM_ [Nothing, Just 1] $ \afterSeqs -> do
        let (pool, epoch) = stepRefresh RefreshLegacy unused afterSeqs False 5000 100 emptyPool
        epoch @?= Nothing
        (pool.staleSinceSec, pool.milestonePts, pool.staleSeqCount) @?= (5000, 100, 0)

  , poolCase "by the number of sequences it does not look at the clock" $ \pool -> do
      let begun = pool { staleSinceSec = 1, milestonePts = 300 }
          epochs seconds = snd <$> drop 1 (scanl (\(now, _) at -> stepRefresh RefreshKeepWays unused (Just 3) False at 300 now) (begun, Nothing) seconds)
          wanted = [Nothing, Nothing, Just 3, Nothing, Nothing, Just 4, Nothing]
      epochs (replicate 7 1) @?= wanted
      epochs [1000, 2000 .. 7000] @?= wanted
      -- progress starts the count again
      let counted = fst $ stepRefresh RefreshKeepWays unused (Just 3) False 1 300 begun
      counted.staleSeqCount @?= 1
      (fst $ stepRefresh RefreshKeepWays unused (Just 3) True 1 300 counted).staleSeqCount @?= 0

  , poolCase "what stays of the states" $ \pool ->
      forM_ [(RefreshLegacy, unused, 0), (RefreshKeepWays, unused, 0), (RefreshRevive, unused, 0), (RefreshPartial, corpusNeededStates $ begunIn pool, 3)] $ \(mode, needed, states) -> do
        let (fresh, epoch) = stepRefresh mode needed Nothing False 5000 300 pool
        assertBool (show mode <> ": no new epoch") $ isJust epoch
        Map.size fresh.states @?= states

  , poolCase "the partial one asks for the states of the corpus only when it begins" $ \pool -> do
      -- there was progress, then it was too soon, by the clock and by the number of sequences
      forM_ [(Nothing, True, 5000), (Nothing, False, 200), (Just 3, False, 5000)] $ \(afterSeqs, broke, now) -> do
        let (same, epoch) = stepRefresh RefreshPartial unused afterSeqs broke now 300 pool
        (epoch, Map.size same.states) @?= (Nothing, 4)

  , poolCase "off is never" $ \pool -> forM_ [Nothing, Just 1] $ \afterSeqs -> do
      let (same, epoch) = stepRefresh RefreshOff unused afterSeqs False 100000 300 pool
      epoch @?= Nothing
      (same.clock, same.staleSinceSec, same.staleSeqCount, Map.size same.states) @?= (pool.clock, pool.staleSinceSec, 0, 4)
  ]
  where
  -- a corpus whose only sequence began at the third state
  begunIn :: StartPool -> Corpus
  begunIn pool = insertCorpus 1 [call 8] (wayOf 3 pool) emptyCorpus

-- | States that are made again after 'RefreshRevive'
revivalTests :: TestTree
revivalTests = testGroup "Revival"
  [ poolCase "the last state that the calls reach, as far as there is room" $ \pool -> do
      let (gone, _) = stepRefresh RefreshRevive unused Nothing False 5000 300 pool
          way = wayOf 3 pool
          revivalOf room = (\it -> (it.revived, it.reviveBy, map (.number) it.wayBefore)) <$> reviveWithin room gone way
      revivalOf 10 @?= Just (3, call <$> [1, 2, 3, 4], [2, 1])
      revivalOf 4 @?= Just (3, call <$> [1, 2, 3, 4], [2, 1])
      revivalOf 3 @?= Just (2, call <$> [1, 2, 3], [1])
      revivalOf 2 @?= Just (1, [call 1], [])
      revivalOf 0 @?= Nothing

  , poolCase "never one before a state that is still there" $ \pool -> do
      let way = wayOf 3 pool
          only kept = pool { states = Map.restrictKeys pool.states (Set.fromList kept) }
      -- the calls from the second state on, and no room for them
      (.revived) <$> reviveWithin 1 (only [2]) way @?= Just 3
      assertBool "a state before the second one" $ isNothing (reviveWithin 0 (only [2]) way)
      assertBool "the first state, for nothing" $ isNothing (reviveWithin 1 (only [1]) (wayOf 2 pool))
      assertBool "there is nothing to do" $ isNothing (reviveWithin 10 pool way)

  , poolCase "the old ways find it, and the next one goes on from there" $ \pool -> do
      let (gone, _) = stepRefresh RefreshRevive unused Nothing False 5000 300 pool
          way = wayOf 3 pool
      found gone way @?= (Nothing, call <$> [1, 2, 3, 4])
      second <- again 3 way gone
      Map.keys second.states @?= [2]
      found second way @?= (Just 2, [call 4])
      wayOf 2 second @?= wayOf 2 pool
      assertBool "the clock has to go forward" $ second.clock > gone.clock
      third <- again 3 way second
      found third way @?= (Just 3, [])
      wayOf 3 third @?= way

  , poolCase "a state that is there already stays as it is" $ \pool -> do
      let more = reviveState 2 10 [call 9] (state pool) pool
      (more.clock, wayOf 2 more) @?= (pool.clock, wayOf 2 pool)

  , poolCase "the pool gets no bigger than it may be" $ \pool -> do
      let without = pool { states = Map.delete 3 pool.states }
          more = reviveState 3 3 [call 4] (state pool) { way = wayOf 2 pool } without
      -- 1 and 2 are pinned
      Map.keys more.states @?= [1, 2, 3]
      (more.frontier, more.diverseFrontier) @?= ([1], [2])
  ]
  where
  state :: StartPool -> SavedState
  state pool = pool.states Map.! 1
  -- as 'Echidna.Agent.Fuzzer.leaveAgain' does
  again :: Int -> [Link] -> StartPool -> IO StartPool
  again room way pool = case reviveWithin room pool way of
    Nothing -> assertFailure "nothing to make again"
    Just it -> do
      vm <- stToIO $ initialVM False
      let whole = foldMap (reverse . (.calls)) it.reviveFrom <> it.reviveBy
          since = drop (sum $ length . (.callsTo) <$> it.wayBefore) whole
      pure $ reviveState it.revived 10 since (ofNoPool vm (reverse whole)) { way = it.wayBefore } pool

-- * Interactions

interactionTests :: TestTree
interactionTests = testGroup "Interactions"
  [ testCase "a function with a contract counts once for each kind" $ do
      let (one, first) = stepInteraction EchidnaDeep "deposit" [1, 1] Set.empty
      (first, Set.toList one) @?= (True, [(EchidnaDeep, "deposit", 1)])
      snd (stepInteraction EchidnaDeep "deposit" [1] one) @?= False
      snd (stepInteraction EchidnaDeep "deposit" [1, 2] one) @?= True
      snd (stepInteraction EchidnaDeep "withdraw" [1] one) @?= True
      snd (stepInteraction MedusishDeep "deposit" [1] one) @?= True
      snd (stepInteraction EchidnaDeep "deposit" [] one) @?= False

  , testCase "a function has so many places" $ do
      let (full, new) = stepInteraction EchidnaDeep "deposit" (addrs 1 20) Set.empty
      (new, Set.size full) @?= (True, maxInteractionsPerFn)
      stepInteraction EchidnaDeep "deposit" (addrs 100 1) full @?= (full, False)
      snd (stepInteraction EchidnaDeep "withdraw" (addrs 100 1) full) @?= True

  , testCase "a kind has so many places" $ do
      let names = ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l", "m", "n", "o", "p", "q"]
          full = foldl' (\seen name -> fst $ stepInteraction EchidnaDeep name (addrs 1 20) seen) Set.empty names
      Set.size full @?= maxSeenInteractions
      stepInteraction EchidnaDeep "r" (addrs 1 1) full @?= (full, False)
      snd (stepInteraction MedusishDeep "r" (addrs 1 1) full) @?= True
  ]
  where
  addrs :: Int -> Int -> [Addr]
  addrs from count = fromIntegral <$> take count [from ..]

-- * The report

reportTests :: TestTree
reportTests = testGroup "Report"
  [ testCase "which kinds learn from each other" $ do
      let off = feedbackFromLegacy False False
          novelty hooks = off { interactionNovelty = True, foundryHooks = hooks } :: FeedbackConf
          shares feedback = map (crossShares feedback)
            [[EchidnaDeep, Foundry], [Echidna, Foundry], [Echidna, Medusish], [Echidna, EchidnaDeep]]
      shares defaultFeedbackConf @?= [True, False, True, True]
      shares off @?= [False, False, False, False]
      shares (novelty FoundryHooksDefault) @?= [True, False, True, True]
      shares (novelty FoundryHooksNever) @?= [False, False, True, True]
      shares (novelty FoundryHooksAlways) @?= [True, True, True, True]
      -- sequences go to the deep kinds whatever the hooks are
      forM_ [off { crossShareCoverage = True }, off { swarmOnBreak = True }] $ \feedback ->
        shares (feedback { foundryHooks = FoundryHooksNever } :: FeedbackConf) @?= [True, False, False, True]

  , testCase "sequences that make a state again have a count of their own" $ do
      let worker = initialWorkerState { core = EchidnaDeep, beginnings = Map.fromList [(BeforeIt, 3), (Revived, 2)] } :: WorkerState
          text = unlines $ ppUsedStarts [worker]
      forM_ ["before that with the calls in between 3", "reviving a state 2"] $ \part ->
        assertBool (part <> " is not in " <> text) $ part `isInfixOf` text
  ]

-- * The same campaign again

deterministicTests :: TestTree
deterministicTests = testGroup "Deterministic"
  [ testCase "it is off without the key, and changes nothing then" $
      forM_ ["", "deterministic: false"] $ \yaml -> do
        conf <- campaign yaml
        (conf.deterministic, conf.workers, conf.feedback, conf.foundryRuns) @?= (False, Nothing, defaultFeedbackConf, WholeRuns)
        assertBool "the line at the start" $ not $ "deterministic" `isInfixOf` ppCampaignFeedback conf

  , testCase "one worker, and no rule by the clock" $ do
      defaultDeterministicRefreshSeqs @?= 2000
      forM_ [ ("", Just 2000), ("workers: 1", Just 2000), ("workers: null", Just 2000)
            , ("feedback:\n  epochRefreshSeqs: null", Just 2000), ("feedback:\n  epochRefreshSeqs: 7", Just 7)
            , ("feedback:\n  epochRefresh: partial", Just 2000), ("feedback:\n  epochRefresh: off", Nothing)
            , ("contractInteractions: false", Nothing) ] $ \(yaml, seqs) -> do
        conf <- campaign $ "deterministic: true\n" <> yaml
        (yaml, conf.deterministic, conf.workers, conf.feedback.epochRefreshSeqs) @?= (yaml, True, Just 1, seqs)
        conf.foundryRuns @?= StepByStep
        assertBool "the line at the start" $ "; deterministic" `isInfixOf` ppCampaignFeedback conf

  , testCase "more workers are refused, also those of the command line" $ do
      forM_ ["0", "2"] $ \workers ->
        wrong ("deterministic: true\nworkers: " <> workers) "deterministic: true requires workers: 1 (or unset)"
      cfg <- right "deterministic: true\nengine: hevm\ncores: []"
      let refused changed = either id (const "nothing") $ checkDeterministic cfg { campaignConf = changed }
          conf = cfg.campaignConf
      refused conf @?= "nothing"
      refused conf { workers = Nothing } @?= "nothing"
      refused conf { workers = Just 4 } @?= "deterministic: true requires workers: 1 (or unset)"
      -- also where nobody asks
      getNFuzzWorkers conf { workers = Just 4 } @?= 1

  , testCase "what goes by the clock or comes from outside is refused" $ do
      let refused yaml = either id (const "nothing") . checkDeterministic <$> right ("engine: hevm\n" <> yaml)
      forM_ [ ("symExec: true", "symExec: false"), ("cores: [echidna-deep, foundry]", "cores without foundry"), ("timeout: 60", "no timeout")
            , ("cluster:\n  isolated: true", "no cluster"), ("mcp:\n  enabled: true", "mcp.enabled: false")
            , ("rpcUrl: http://127.0.0.1:9", "rpcBlock with an rpcUrl") ] $ \(yaml, needed) -> do
        why <- refused $ "deterministic: true\n" <> yaml
        assertBool (yaml <> ": " <> why) $ ("deterministic: true requires " <> needed) `isPrefixOf` why
        refused yaml >>= (@?= "nothing")
      refused "deterministic: true\nrpcUrl: http://127.0.0.1:9\nrpcBlock: 1" >>= (@?= "nothing")

  , testCase "the kinds of workers that it has without the key cores are all allowed" $ do
      cfg <- right "deterministic: true"
      checkDeterministic cfg @?= Right ()
      checkCores cfg @?= Right ()
      assertBool "foundry" $ Foundry `notElem` cfg.campaignConf.cores

  , testCase "nothing runs beside the worker" $ when Evm2.available $ do
      let beside deterministic = do
            (env, vm, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf ->
              conf { cores = [Medusish], workers = Just 1, deterministic }
            (withQueue, stop) <- withThreads env vm
            stop
            pruners <- startPruning env vm 1
            mapM_ killThread pruners
            pure (isJust withQueue.hevmQueue, length pruners)
      beside True >>= (@?= (False, 0))
      beside False >>= (@?= (True, 1))

  , testCase "two campaigns with the same seed are the same, in hevm" $ sameTwice "hevm"
  , testCase "two campaigns with the same seed are the same, in evm2" $ when Evm2.available $ sameTwice "evm2"
  ]
  where
  sameTwice :: String -> Assertion
  sameTwice engine = do
    first@(corpus, _, _, _, epochs, _) <- outcomeOf engine
    assertBool "no sequence was kept" $ not (null corpus)
    assertBool "the pool was never refreshed" $ epochs > 0
    outcomeOf engine >>= (@?= first)

  -- the corpus, instructions, jumps, failed tests with their calls, refreshes of the pool, calls
  outcomeOf :: String -> IO ([(Int, [Tx])], Int, Int, [(String, [Tx])], Int, Int)
  outcomeOf engine = do
    campaignConf <- campaign $ unlines
      [ "deterministic: true", "seed: 42", "testLimit: 400", "shrinkLimit: 0", "seqLen: 10"
      , "cores: [echidna-deep]", "engine: " <> engine
      -- so few that it happens in a short campaign
      , "feedback:", "  epochRefreshSeqs: 5" ]
    (env, worker) <- runContract "cores/Cores.sol" (Just "Steps") (overrideQuiet defaultConfig
      { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }, campaignConf }) FuzzWorker
    corpus <- corpusEntries <$> readIORef (corpusFor env EchidnaDeep)
    points <- readPrimVar env.coveragePoints
    edges <- readPrimVar env.coverageEdgePoints
    failed <- filter didFail <$> traverse readIORef env.testRefs
    epochs <- maybe (pure 0) (fmap (.epochCount) . readIORef) env.starts
    pure (corpus, points, edges, [ (show test.testType, test.reproducer) | test <- failed ], epochs, worker.ncalls)

-- * Helpers

campaign :: String -> IO CampaignConf
campaign yaml = either assertFailure pure $ decoded yaml

decoded :: String -> Either String CampaignConf
decoded yaml = (.campaignConf) <$> decodedWhole yaml

decodedWhole :: String -> Either String EConfig
decodedWhole yaml = case Y.decodeEither' (BS8.pack yaml) of
  Right (conf :: EConfigWithUsage) -> Right conf.econfig
  Left e -> Left $ show e

-- | The whole config
right :: String -> IO EConfig
right yaml = either assertFailure pure $ decodedWhole yaml

feedbackOf :: String -> IO FeedbackConf
feedbackOf yaml = (.feedback) <$> campaign yaml

-- | This config is refused, with these words.
wrong :: String -> String -> Assertion
wrong yaml part = case decoded yaml of
  Left e -> assertBool e $ part `isInfixOf` e
  Right _ -> assertFailure $ "not refused: " <> yaml

-- | The states that a refresh needs, where it must not look at them
unused :: Set.Set Int
unused = error "the states that the corpus needs were evaluated"

-- | A test of a pool whose states 1, 2 and 3 follow each other, with 4 alone. All have the same
-- VM, which no pool looks at.
poolCase :: String -> (StartPool -> Assertion) -> TestTree
poolCase name check = testCase name $ do
  vm <- stToIO $ initialVM False
  let leave lane since way = addStateWith lane 10 (call <$> since) (ofNoPool vm []) { way }
      one = leave BreakLane [1] [] emptyPool
      two = leave DiverseLane [2, 3] (wayOf 1 one) one
      three = leave NoFrontier [4] (wayOf 2 two) two
      four = leave NoFrontier [5] [] three
  check four
    { staleSinceSec = 100
    , milestonePts = 300
    , epochCount = 2
    }

wayOf :: Int -> StartPool -> [Link]
wayOf at pool = (pool.states Map.! at).way

-- | 'nearest', with the number of the state in place of it
found :: StartPool -> [Link] -> (Maybe Int, [Tx])
found pool way = (start >>= number, between)
  where
  (start, between) = nearest pool way
  number saved = case saved.way of
    link : _ -> Just link.number
    [] -> Nothing

call :: Int -> Tx
call n = basicTx "f" [AbiUInt 256 (fromIntegral n)] 0x10000 0x20000 maxGasPerBlock (0, 0)
