{-# LANGUAGE DerivingStrategies #-}

-- | Workers of different kinds in one campaign, see "Echidna.Types.Core".
module Tests.Cores (coreTests, Campaign, prepare, prepareFor, prepareWith, fuzzAs) where

import Control.Concurrent (ThreadId, forkFinally, forkIO, isEmptyMVar, mkWeakThreadId, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.STM (STM, TChan, atomically, dupTChan, newBroadcastTChanIO, tryReadTChan)
import Control.Exception (ErrorCall(..), evaluate, throwIO, try)
import Control.Monad (forM, forM_, replicateM, void, when)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Random.Strict (MonadRandom(..), Rand, RandT, StdGen, evalRand, evalRandT, mkStdGen)
import Control.Monad.Reader (ReaderT, runReaderT)
import Control.Monad.State.Strict (MonadIO(..), StateT, evalStateT, gets, modify', runStateT, state)
import Data.ByteString.Char8 qualified as BS8
import Data.Foldable (toList)
import Data.IORef (modifyIORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (genericLength, isInfixOf, isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Vector qualified as V
import Data.Yaml qualified as Y
import GHC.Conc (ThreadStatus(..), threadStatus)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Mem (performMajorGC)
import System.Mem.Weak (Weak, deRefWeak)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import EVM (cheatCode)
import EVM.ABI (AbiType(..), AbiValue(..))
import EVM.Solidity (BuildOutput(..), Contracts(..), SolcContract(..))
import EVM.Types (Expr(ConcreteBuf, Lit, LogEntry), VM(..), VMType(Concrete), W256, keccak')
import EVM.Types qualified as EVM (Env(..))

import Common (overrideQuiet, runContract, solcV, solved, testContract', withSolcVersion)
import Echidna (prepareContract, withoutSourceHash)
import Echidna.ABI (abiCalldata, GenDict(..), MedusaStart(..), dictFor, emptyDict, genAbiValueM, learnValues, medusaInt)
import Echidna.Agent.Fuzzer (FuzzerAgent(..), genMedusishSeq, ownMaterial)
import Echidna.Config (checkCores, defaultConfig)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Evm2 (judgeIn)
import Echidna.Exec (execTxWithCov)
import Echidna.Evm2 (newJudging)
import Echidna.Execution (beginningAt, callseqDeciding, callseqFrom, callseqWith, keepSequence, updateTests)
import Echidna.LogicalCoverage (CallStats(..), LogicalCoverage(..), logicalCoverageByCore)
import Echidna.Minimize.Replay (compactVM)
import Echidna.Mutator.Medusish (Slot(..), Strategy(..), arrange, medusishBase, pickStrategy)
import Echidna.Output.Corpus (loadTxs, saveCorpusEvent)
import Echidna.Prune (pruneCorpus)
import Echidna.Solidity (compileContracts)
import Echidna.SourceAnalysis.Literals (Literals(..), medusaLiterals)
import Echidna.SourceAnalysis.Slither (SlitherInfo(..), emptySlitherInfo, medusaConstants)
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Transaction (changeTx, genTx)
import Echidna.Types (ExecException(..))
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..), corpusFor)
import Echidna.Types.Cluster (ClusterConf(..), SequenceOrigin(..))
import Echidna.Types.Core (CoreKind(..), DictionaryLimits(..), HowMany(..), Keep(..), NewRule(..), Rules(..), ValueRule(..), coreOf, rulesOf, splitAmong, switches, switchesOff)
import Echidna.Types.Corpus (corpusEntries, corpusFromList, corpusNull, corpusSize, emptyCorpus)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Feedback (feedbackFromLegacy)
import Echidna.Types.Solidity (Filter(..), SolConf(..))
import Echidna.Types.SavedState (Beginning(..), SavedState(..), StartPool(..), addState, emptyPool, nearest, ofNoPool, useState)
import Echidna.Types.Stored (emptyStoredPool)
import Echidna.Types.Test (EchidnaTest(..), FailsOn(..), TestState(..), TestType(..), didFail)
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..))
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerType(..))
import Echidna.Types.World (MedusaFunctions(..), World(..))
import Echidna.UI.Report (ppCampaign)

coreTests :: TestTree
coreTests = testGroup "Kinds of workers"
  [ testCase "a plain echidna worker keeps the calls of a seed the same" $
      withSolcVersion (Just (>= solcV (0,8,25))) $ do
        -- Re-recorded after log-scale default time delays (d6ce349d) and weight-balanced corpus
        -- draws (ec0e430e) changed the RNG draws of a seed while keeping Hevm and FastEvm identical.
        let recorded = 0x0837b5e5fff7b4132f7655e8c63b2d8fae7be908d60c9f9316df13e01f8305cc
        hevm <- fingerprint Hevm
        -- first whether the engines agree: only then another number can be the one to record
        when Evm2.available $ fingerprint FastEvm >>= assertEqual "evm2 does not do the same as hevm" hevm
        assertEqual "not what was recorded" recorded hevm
  , testCase "cores and switchesOff in a config file" $ do
      map (coreOf []) [0 .. 3] @?= [Echidna, Echidna, Echidna, Echidna]
      map (coreOf defaultConfig.campaignConf.cores) [0 .. 3] @?= [EchidnaDeep, MedusishDeep, Foundry, EchidnaDeep]
      both <- right "cores: [echidna, medusish]"
      map (coreOf both.campaignConf.cores) [0 .. 3] @?= [Echidna, Medusish, Echidna, Medusish]
      map (coreOf [Echidna, Echidna, Foundry]) [0 .. 5] @?= [Echidna, Echidna, Foundry, Echidna, Echidna, Foundry]
      both.campaignConf.medusishRules @?= rulesOf Medusish
      less <- right "cores: [medusish]\nswitchesOff: [arithmetic, freshShare]"
      less.campaignConf.medusishRules @?= (rulesOf Medusish) { arithmetic = False, freshShare = 0 }
      -- with everything off nothing is left of the other kind
      switchesOff (fst <$> switches) (rulesOf Medusish) @?= Right (rulesOf Echidna)
      deep <- right "cores: [echidna, echidna-deep, foundry]"
      deep.campaignConf.cores @?= [Echidna, EchidnaDeep, Foundry]
      wrong "cores: [medusa]" "unknown kind of worker"
      wrong "switchesOff: [arithmetics]" "unknown rule"
  , testCase "how many sequences of deep workers begin after setUp" $ do
      forM_ [("", 0.5), ("fromSetUp: 0", 0), ("fromSetUp: 0.3", 0.3), ("fromSetUp: 1", 1)] $ \(yaml, wanted) ->
        right yaml >>= \conf -> conf.campaignConf.fromSetUp @?= wanted
      forM_ ["1.5", "-0.1"] $ \share ->
        (either id (const "nothing") . checkCores <$> right ("fromSetUp: " <> share)) >>= (@?= "fromSetUp: a number from 0 to 1")
  , testCase "how many foundry workers use saved states" $ do
      forM_ [("", ShareOfWorkers 0.5), ("true", ShareOfWorkers 1), ("false", SoManyWorkers 0), ("3", SoManyWorkers 3), ("0.5", ShareOfWorkers 0.5), ("1", SoManyWorkers 1)] $ \(yaml, wanted) ->
        right ("foundrySavedStates: " <> yaml) >>= \conf -> conf.campaignConf.foundrySavedStates @?= wanted
      wrong "foundrySavedStates: -1" "a number of workers"
      wrong "foundrySavedStates: 1.5" "foundrySavedStates"
  , testCase "how much the dictionary of foundry workers holds" $ do
      let limits yaml = (.campaignConf.foundryDictionary) <$> right yaml
      limits "" >>= (@?= DictionaryLimits Nothing Nothing Nothing)
      limits "foundryMaxFuzzDictionaryValues: 50\nfoundryMaxFuzzDictionaryAddresses: max\nfoundryMaxFuzzDictionaryLiterals: 7"
        >>= (@?= DictionaryLimits (Just 50) (Just maxBound) (Just 7))
      forM_ ["0", "-1", "1.5", "many", "true", "[5]"] $ \value -> do
        wrong ("foundryMaxFuzzDictionaryValues: " <> value) "foundryMaxFuzzDictionaryValues: a number from 1, or max"
        wrong ("foundryMaxFuzzDictionaryLiterals: " <> value) "foundryMaxFuzzDictionaryLiterals: a number from 1, or max"
  , testCase "what other kinds of workers cannot have is refused" $ do
      let refused yaml = either id (const "nothing") . checkCores <$> right yaml
      refused "cores: [medusish]\nengine: hevm" >>= (@?= "medusish workers need engine: evm2")
      refused "cores: [foundry]\nengine: hevm" >>= (@?= "foundry workers need engine: evm2")
      refused "cores: [echidna]\nengine: hevm" >>= (@?= "nothing")
      when Evm2.available $ do
        let foundry more = refused $ "cores: [echidna, foundry]\nengine: evm2" <> more
        foundry "" >>= (@?= "nothing")
        refused "cores: [echidna, medusish, foundry]\nengine: evm2" >>= (@?= "nothing")
        refused "cores: [medusish]\nengine: evm2\nallEvents: true"
          >>= (@?= "medusish workers need allEvents: false, with it every call runs in hevm")
        refused "cores: [echidna, medusish, foundry]\nengine: evm2\nworkers: 3\ncluster:\n  isolated: true" >>= (@?= "nothing")
        refused "cores: [medusish]\nengine: evm2\nworkers: 2\ncluster:\n  isolated: true"
          >>= (@?= "a shard with medusish workers needs an echidna worker too, to replay what other shards found")
        refused "cores: [echidna-deep, medusish-deep, foundry]\nengine: evm2\nworkers: 3\ncluster:\n  isolated: true" >>= (@?= "nothing")
        refused "cores: [medusish-deep, foundry]\nengine: evm2\nworkers: 2\ncluster:\n  isolated: true"
          >>= (@?= "a shard with medusish-deep workers needs an echidna worker too, to replay what other shards found")
        refused "cores: [echidna-deep]\nengine: evm2\ncoverage: false" >>= (@?= "echidna-deep workers need coverage: true")
        foundry "\ncoverage: false" >>= (@?= "foundry workers need coverage: true")
        foundry "\nallEvents: true" >>= (@?= "foundry workers need allEvents: false, with it every call runs in hevm")
        foundry "\nworkers: 2\ncluster:\n  isolated: true" >>= (@?= "nothing")
        refused "cores: [foundry, echidna]\nengine: evm2\nworkers: 1\ncluster:\n  isolated: true"
          >>= (@?= "a shard with foundry workers needs an echidna worker too, to replay what other shards found")
  , testCase "sourceNumbers: the dictionary has the numbers of the sources" $ do
      let dictionary cores sourceNumbers = do
            (_, _, dict) <- prepare "cores/Numbers.sol" "Numbers" Hevm $ \conf -> conf { cores, sourceNumbers }
            pure dict.constants
          numbers size dict = Set.map (\case { AbiUInt _ n -> toInteger n; _ -> 0 }) $ Map.findWithDefault mempty (AbiUIntType size) dict
          near = Set.fromList [9997 .. 10003]
      without <- dictionary [] Nothing
      near `Set.intersection` numbers 256 without @?= mempty
      with <- dictionary [Echidna, Medusish] Nothing
      near Set.\\ (numbers 256 with `Set.intersection` numbers 16 with) @?= mempty
      -- a sum of two numbers is known, with the name of a constant it is not
      [ n | n <- [10 ^ (18 :: Int), 10 ^ (24 :: Int), 86407, 2 ^ (64 :: Int) - 1, 20000], n `Set.notMember` numbers 256 with ] @?= [20000]
      Map.lookup AbiStringType with @?= Just (Set.fromList [AbiString "a word"])
      dictionary [Echidna, Medusish] (Just False) >>= (@?= without)
      dictionary [Echidna, Echidna] Nothing >>= (@?= without)
      dictionary [] (Just True) >>= (@?= with)
  , testCase "every kind replays all sequences" $ do
      splitAmong (replicate 3 Echidna) ['a' .. 'g'] @?= ["abc", "de", "fg"]
      splitAmong [Echidna, Medusish, Echidna, Medusish] ['a' .. 'e'] @?= ["abc", "abc", "de", "de"]
      splitAmong [Echidna, Medusish, Medusish] ['a'] @?= ["a", "a", ""]
      splitAmong [Echidna, Foundry, Echidna, Foundry] ['a' .. 'c'] @?= ["ab", "abc", "c", "abc"]
      splitAmong [] ['a'] @?= []
  , testCase "an echidna-deep worker begins where kept sequences ended, and changes nothing for the others" $ when Evm2.available $ do
      let campaign cores numbers = do
            made@(env, _, _) <- prepare "cores/Cores.sol" "Far" FastEvm $ \conf ->
              conf { cores, workers = Just 2, seqLen = 100, testLimit = 60000, sourceNumbers = Just False }
            forM_ numbers (`fuzzAs` made)
            pure env
          farTest env = filter ((== "(\"far\",[])") . show . (.testType)) <$> traverse readIORef env.testRefs
      alone <- campaign [] [0]
      map didFail <$> farTest alone >>= (@?= [False])
      -- first the echidna worker, whose last sequences the other one begins at
      env <- campaign [Echidna, EchidnaDeep] [0, 1]
      plain <- corpusEntries <$> readIORef alone.corpusRef
      readIORef env.corpusRef >>= (@?= plain) . corpusEntries
      map (\test -> (didFail test, test.workerId, length test.reproducer > 150)) <$> farTest env >>= (@?= [(True, Just 1, True)])
      own <- map snd . corpusEntries <$> readIORef (corpusFor env EchidnaDeep)
      assertBool "nothing was kept, or calls before a start" $ not (null own) && all ((<= 100) . length) own
      -- and the other way round: it does what it does alone
      other <- campaign [Echidna, EchidnaDeep] [1, 0]
      readIORef other.corpusRef >>= (@?= plain) . corpusEntries
      kept <- statesOf other
      let isPool states = not (null states) && all ((<= 400) . length . (.calls)) states
      assertBool "no states, or too long a way to one" $ isPool kept
      -- a medusish worker leaves states as well
      byMedusish <- campaign [Medusish, EchidnaDeep] [0]
      statesOf byMedusish >>= assertBool "no states of a medusish worker" . isPool
  , testCase "the report says who left the state that a failure began at" $ when Evm2.available $ do
      made@(env, _, _) <- prepare "cores/Cores.sol" "Far" FastEvm $ \conf ->
        conf { cores = [Echidna, EchidnaDeep], workers = Just 2, seqLen = 100, testLimit = 60000, sourceNumbers = Just False }
      states <- forM [0, 1] (`stateAfter` made)
      report <- lines <$> runReaderT (ppCampaign states) env
      let found = concat [ line | line <- report, "Found by: far()" `isPrefixOf` line ]
      assertBool found $ ", from a state of echidna" `isInfixOf` found
      -- the echidna worker ran first and began none of its sequences at such a state
      let used = (.usedStarts) <$> states
      Map.keys <$> used @?= [[], [Echidna, EchidnaDeep]]
      let sums = (sum $ fst <$> concatMap toList used, sum $ snd <$> concatMap toList used)
      assertBool (show sums) $ snd sums > 0 && fst sums > snd sums && fst sums <= sum ((.ncallseqs) <$> states)
      length [ () | line <- report, "Began at states: echidna-deep at those of echidna " `isPrefixOf` line ] @?= 1
  , testCase "counting where sequences began does not keep the old states of a worker" $ do
      made@(_, vm, _) <- prepare "cores/Cores.sol" "Far" Hevm id
      let start = (ofNoPool vm []) { leftBy = Just Echidna }
          runOne = void $ callseqWith (Just $ beginningAt $ Just start) Generated (pure ()) vm []
      (gone, used) <- asWorker (rulesOf EchidnaDeep) made $ do
        -- something that only the state of the worker holds during the first sequence
        weak <- liftIO (forkIO $ pure ()) >>= \thread -> do
          modify' $ \s -> s { runningThreads = [thread] }
          liftIO $ mkWeakThreadId thread
        runOne
        modify' $ \s -> s { runningThreads = [] }
        runOne
        gone <- liftIO $ performMajorGC >> isNothing <$> deRefWeak weak
        (gone,) <$> gets (.usedStarts)
      used @?= Map.singleton Echidna (2, 0)
      assertBool "the state during the first sequence is still there" gone
  , testCase "a state that is kept does not refer to those before it" $ when Evm2.available $ do
      (env, vm, _) <- prepare "cores/Cores.sol" "Steps" FastEvm id
      let forgets = forgetsWith compactVM
          forgetsWith keep calls = do
            (marked, weak) <- withMark vm
            (_, end) <- runReaderT (runStateT (forM_ calls $ execTxWithCov (V.head env.coverageSlots)) marked) env
            kept <- evaluate $ keep end
            performMajorGC
            forgotten <- isNothing <$> deRefWeak weak
            -- it is still in use here
            _ <- evaluate $ length kept.logs
            pure forgotten
          -- only the state before the first call has this event, which nobody reads, and only
          -- the event has the thread
          withMark :: VM Concrete -> IO (VM Concrete, Weak ThreadId)
          withMark before = do
            thread <- forkIO $ pure ()
            let wait = threadStatus thread >>= \status -> when (status /= ThreadFinished) $ threadDelay 1000 >> wait
            wait
            (before { logs = [LogEntry (Lit $ fromIntegral $ length $ show thread) (ConcreteBuf "") []] },) <$> mkWeakThreadId thread
          works = [call "first" 5, call "second" 3]
      -- nobody has looked at the events; the last call of the second one reverts
      sequence [forgets works, forgets (works <> [call "first" 1]), forgets [call "first" 1], forgets []] >>= (@?= replicate 4 True)
      -- a state that is kept as it is has all events of its sequence, or this test shows nothing
      forgetsWith id works >>= (@?= False)
  , testCase "only workers of deep kinds find a number that stands only in the storage" $ when Evm2.available $ do
      let campaign seed cores seqLen = prepareFile "cores/Stored.sol" seed "Stored" FastEvm $ \conf ->
            conf { cores, workers = Just $ fromIntegral $ length cores, seqLen, testLimit = 20000 }
          finds kind seed = do
            made@(env, _, _) <- campaign seed [kind] 10
            fuzzAs 0 made
            any didFail <$> mapM readIORef env.testRefs
          howOften kind = length . filter id <$> mapM (finds kind) [1 .. 5]
      mapM howOften [Echidna, Medusish, EchidnaDeep, MedusishDeep] >>= (@?= [0, 0, 5, 5])
      -- with one call to a sequence the number can only come with the state, here from another kind
      made@(env, _, _) <- campaign 7 [Echidna, EchidnaDeep] 1
      fuzzAs 0 made
      left <- statesOf env
      assertBool "states without values" $ not (null left) && any ((/= emptyStoredPool) . (.storedValues)) left
      any didFail <$> mapM readIORef env.testRefs >>= (@?= False)
      fuzzAs 1 made
      any didFail <$> mapM readIORef env.testRefs >>= (@?= True)
  , testCase "a deep worker takes up a kept sequence where that began" $ when Evm2.available $ do
      -- in most states of the pool nothing works any more, so they only show what a find is
      -- worth when they are left alone
      ends <- forM [EchidnaDeep, MedusishDeep] $ \kind -> forM [1 .. 7] $ \seed -> do
        made@(env, _, _) <- prepareFile "cores/Ladder.sol" seed "Ladder" FastEvm $ \conf ->
          conf { cores = [kind], workers = Just 1, seqLen = 10, startsKept = 8, fromSetUp = 0, stopOnFail = True, testLimit = 100000, shrinkLimit = 0 }
        ended <- stateAfter 0 made
        failed <- any didFail <$> mapM readIORef env.testRefs
        pure (failed, Map.findWithDefault 0 OwnState ended.beginnings)
      let found = length . filter fst <$> ends
      assertBool ("too few of 7 seeds: " <> show found) $ all (>= 5) found
      assertBool "no sequence began at the state of a kept one" $ all (any $ (> 0) . snd) ends
  , testCase "a set share of the sequences of a deep worker begins after setUp" $ when Evm2.available $
      forM_ [EchidnaDeep, MedusishDeep] $ \kind -> do
        let share fromSetUp = do
              made <- prepareFile "cores/Ladder.sol" 1 "Ladder" FastEvm $ \conf ->
                conf { cores = [kind], workers = Just 1, seqLen = 10, fromSetUp, testLimit = 20000, shrinkLimit = 0 }
              ended <- stateAfter 0 made
              pure (fromIntegral (Map.findWithDefault 0 AfterSetUp ended.beginnings) / fromIntegral (sum ended.beginnings) :: Double)
        [none, half, whole] <- mapM share [0, 0.5, 1]
        whole @?= 1
        assertBool (show (kind, none, half)) $ half >= 0.45 && half < 1 && none < half
  , testCase "an echidna-deep worker takes known addresses more often" $ do
      let own = AbiAddress 0x1234
          dict = emptyDict { constants = Map.singleton AbiAddressType (Set.singleton own), pKnownAddress = 0.4 }
          share rules = length (filter (== own) $ evalRand (replicateM 1000 $ genAbiValueM (dictFor rules dict) AbiAddressType) (mkStdGen 1)) `div` 50
      assertBool "not two in five" $ share (rulesOf Echidna) `elem` [7, 8]
      assertBool "not three in four" $ share (rulesOf EchidnaDeep) `elem` [14, 15]
  , testCase "the pool drops the state that was left alone for the longest time" $ do
      (_, vm, _) <- prepare "cores/Cores.sol" "Steps" Hevm id
      let state calls = ofNoPool vm calls
          wayOf at pool = foldMap (.way) $ Map.lookup at pool.states
          add since before pool = addState 3 since (state []) { way = wayOf before pool } pool
          (a, b, c) = (call "first" 1, call "first" 2, call "second" 3)
          -- the second one lies on the way from the first one to the third one
          three = add [c] 2 $ add [b] 1 $ add [a] 0 emptyPool
          use at pool = foldr useState pool $ Map.lookup at pool.states
          foundAt pool at = let (start, between) = nearest pool $ wayOf at three in (take 1 . (.way) <$> start, between)
          here at = Just $ take 1 $ wayOf at three
      Map.keys three.states @?= [1, 2, 3]
      foundAt three 3 @?= (here 3, [])
      -- without a use the first one goes, and with it the second one; numbers never come back
      let later = add [] 0 $ use 1 three
      Map.keys later.states @?= [1, 3, 5]
      foundAt later 2 @?= (here 1, [b])
      let last' = add [] 0 $ add [] 0 $ add [] 0 later
      foundAt last' 3 @?= (Nothing, [a, b, c])
  , testCase "a medusish-deep worker begins at states of the pool, and changes nothing for a medusish one" $ when Evm2.available $ do
      let campaign cores numbers = do
            made@(env, _, _) <- prepare "cores/Cores.sol" "Far" FastEvm $ \conf ->
              conf { cores, workers = Just 2, seqLen = 100, testLimit = 30000, shrinkLimit = 0 }
            states <- forM numbers (`stateAfter` made)
            pure (env, (.usedStarts) <$> states)
      (alone, _) <- campaign [Medusish] [0]
      plain <- corpusEntries <$> readIORef (corpusFor alone Medusish)
      assertBool "the medusish worker kept nothing" $ not (null plain)
      -- it takes what the other kind left, and what its own sequences leave
      (env, used) <- campaign [Medusish, MedusishDeep] [0, 1]
      Map.keys <$> used @?= [[], [Medusish, MedusishDeep]]
      readIORef (corpusFor env Medusish) >>= (@?= plain) . corpusEntries
      own <- map snd . corpusEntries <$> readIORef (corpusFor env MedusishDeep)
      assertBool "nothing was kept, or calls before a start" $ not (null own) && all ((<= 100) . length) own
      (other, usedAlone) <- campaign [Medusish, MedusishDeep] [1, 0]
      Map.keys <$> usedAlone @?= [[MedusishDeep], []]
      readIORef (corpusFor other Medusish) >>= (@?= plain) . corpusEntries
  , testCase "a failure of a medusish-deep worker has all calls from setUp on" $ when Evm2.available $ do
      made@(env, _, _) <- prepare "cores/Cores.sol" "Far" FastEvm $ \conf ->
        conf { cores = [MedusishDeep], seqLen = 100, testLimit = 60000, shrinkLimit = 0 }
      fuzzAs 0 made
      let failed e = filter didFail <$> traverse readIORef e.testRefs
      calls <- failed env >>= \case
        [test] | length test.reproducer > 150 -> pure test.reproducer
        tests -> assertFailure $ show [ (test.testType, length test.reproducer) | test <- tests ]
      -- what hevm said there it says again, in a campaign that knows only these calls
      (again, vm, dict) <- prepare "cores/Cores.sol" "Far" Hevm $ \conf -> conf { testLimit = 0, shrinkLimit = 0 }
      bus <- newBroadcastTChanIO
      stateRef <- newIORef initialWorkerState
      runAgent (FuzzerAgent 0 0 vm dict [("", pure $ Just calls)] 0 stateRef True) bus again
      map (.testType) <$> failed again >>= \types -> length types @?= 1
  , testCase "each kind has a corpus of its own" $ do
      -- by the rules of an echidna worker, so that only the corpus differs
      campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf ->
        conf { cores = [Echidna, Medusish], medusishRules = rulesOf Echidna, workers = Just 2, testLimit = 2000 }
      let sizes = (,) <$> (corpusSize <$> readIORef env.corpusRef) <*> (corpusSize <$> readIORef (corpusFor env Medusish))
      fuzzAs 1 campaign
      (none, some) <- sizes
      none @?= 0
      assertBool "the medusish worker kept nothing" $ some > 0
      fuzzAs 0 campaign
      (_, after) <- sizes
      after @?= some
      -- on its own the echidna worker finds what it needs
      other@(env', _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 2000 }
      fuzzAs 0 other
      kept <- corpusSize <$> readIORef env'.corpusRef
      assertBool "the echidna worker kept nothing" $ kept > 0
      corpusSize <$> readIORef (corpusFor env' Medusish) >>= (@?= 0)
  , testCase "the calls of each function for each kind" $ do
      let calls n = LogicalCoverage $ Map.singleton "f()" CallStats
            { totalCalls = n, successCalls = n, failedCalls = 0, calldataLenMin = Nothing, calldataLenMax = Nothing
            , revertReasons = mempty, argStatsSuccess = [], argStatsFailure = [] }
          -- the last one is no fuzz worker
          states = [ initialWorkerState { workerId, logicalCoverage = calls n } | (workerId, n) <- zip [0 ..] [1, 2, 4, 8, 16] ]
          conf = defaultConfig.campaignConf { cores = [Echidna, Foundry], workers = Just 4 }
      logicalCoverageByCore conf states @?= Map.fromList [("echidna", calls 5), ("foundry", calls 10)]
  , testCase "the end report has a line for each kind when there are several" $ do
      let report cores = do
            (env, state) <- runContract "cores/Cores.sol" (Just "Steps") (overrideQuiet defaultConfig)
              { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
              , campaignConf = defaultConfig.campaignConf { cores, sourceNumbers = Just False, engine = Hevm, seed = Just 7, testLimit = 1000, shrinkLimit = 0 }
              } FuzzWorker
            lines <$> runReaderT (ppCampaign [state]) env
      plain <- report []
      report [Echidna] >>= (@?= plain)
      several <- report [Echidna, Medusish]
      map (takeWhile (/= ',')) (filter (`notElem` plain) several) @?=
        ["Corpus size: " <> drop 13 (concat $ filter ("Corpus size: " `isPrefixOf`) plain) <> " echidna + 0 medusish", "echidna: workers 1", "medusish: workers 0"
        , "Found by: fourth(uint16[]): echidna after 11 calls of a worker", "Failures found by: only echidna 1"]
  , testCase "a failure belongs to the first worker that found it" $ do
      env@(theEnv, vm, dict) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { workers = Just 2, shrinkLimit = 200, testLimit = 4000 }
      fuzzAs 0 env
      failed <- filter didFail <$> traverse readIORef theEnv.testRefs
      let calls = concat $ take 1 [ test.reproducer | test <- failed, not (null test.reproducer) ]
      assertBool "no failure to replay" $ not (null calls)
      -- both replay it at the same time in a new campaign
      (again, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { workers = Just 2, shrinkLimit = 200 }
      owners <- newIORef Map.empty
      told <- atomically $ dupTChan again.eventQueue
      ends <- forM [0, 1] $ \number -> do
        bus <- newBroadcastTChanIO
        stateRef <- newIORef initialWorkerState
        end <- newEmptyMVar
        void $ forkFinally (runAgent (FuzzerAgent number number vm dict [("", pure $ Just calls)] 200 stateRef True) bus again) (putMVar end)
        pure end
      let watch = do
            tests <- traverse readIORef again.testRefs
            modifyIORef' owners $ Map.unionWith Set.union $
              Map.fromList [ (show test.testType, Set.fromList $ toList test.workerId) | test <- tests, didFail test ]
            running <- or <$> traverse isEmptyMVar ends
            when running $ threadDelay 100 >> watch
      watch
      traverse takeMVar ends >>= mapM_ (either throwIO pure)
      seen <- readIORef owners
      assertBool "nothing failed" $ not (Map.null seen)
      Map.filter ((/= 1) . Set.size) seen @?= Map.empty
      events <- allOf told
      let falsified = [ show test.testType | (_, WorkerEvent _ _ (TestFalsified test)) <- events ]
      sort falsified @?= Map.keys seen
  , testCase "what a worker made of a test that is no longer its own is dropped" $ do
      (env, _, dict) <- prepare "cores/Cores.sol" "Steps" Hevm id
      testRef <- maybe (assertFailure "no tests") pure $ listToMaybe env.testRefs
      let change by = modifyIORef' testRef $ \test -> test { state = Large by, workerId = Just by }
          state = initialWorkerState { genDict = dict } :: WorkerState
          update f = void $ evalRandT (runReaderT (runStateT (updateTests f) state) env) (mkStdGen 1)
          this test = test.testType
      first <- this <$> readIORef testRef
      -- another worker finds the failure, then a third one takes over its shrinking
      forM_ [1, 2] $ \other -> do
        update $ \test -> if this test /= first then pure Nothing else
          Just test { state = Large 99, workerId = Just 0 } <$ liftIO (change other)
        (.workerId) <$> readIORef testRef >>= (@?= Just other)
  , testCase "for whom a call is new, by the kind of the worker" $ when Evm2.available $ do
      let judges cores = do
            (env, _, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf -> conf { cores, workers = Just $ fromIntegral $ length cores }
            evm2 <- maybe (assertFailure "no evm2") pure env.evm2
            pure $ judgeIn env evm2 <$> take (length cores) (toList env.coverageSlots)
      judges [Echidna, Medusish, Foundry] >>= (@?= [Just (Echidna, EchidnaNew), Just (Medusish, MedusaNew), Just (Foundry, NewToAll)])
      judges [Echidna, Foundry] >>= (@?= [Just (Echidna, EchidnaNew), Nothing])
      judges [Echidna] >>= (@?= [Nothing])
      judges [Foundry] >>= (@?= [Nothing])
  , testCase "an echidna worker finds the same beside another kind" $ when Evm2.available $ do
      let corpusOf cores workersBefore = do
            campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf -> conf { cores, sourceNumbers = Just False, workers = Just 2, testLimit = 20000 }
            mapM_ (`fuzzAs` campaign) workersBefore
            fuzzAs 0 campaign
            points <- readPrimVar env.coveragePoints
            (, points) . corpusEntries <$> readIORef env.corpusRef
      -- on its own, with what is new to all workers
      alone@(corpus, points) <- corpusOf [] []
      assertBool "too little was found" $ length corpus > 3
      -- with what is new to its kind; then after a medusish worker found the same or more
      corpusOf [Echidna, Medusish] [] >>= (@?= alone)
      (beside, more) <- corpusOf [Echidna, Medusish] [1]
      beside @?= corpus
      assertBool "the coverage of all lost something" $ more >= points
  , testCase "a sequence is kept up to each call that found something" $
      withSystemTempDirectory "corpus" $ \dir -> do
        campaign@(env, vm, _) <- prepare "cores/Cores.sol" "Finds" Hevm $ \conf -> conf { corpusDir = Just dir }
        events <- atomically $ dupTChan env.eventQueue
        let calls = [call "plain" 1, call "plain" 2, call "branch" 7, call "plain" 3, call "plain" 4]
            run = void . callseqFrom Generated (pure ()) vm
        asWorker (rulesOf Echidna) { keep = UpToFinding } campaign $ do
          -- everything but the two branches is known after this
          run $ [call name x | name <- ["plain", "branch"], x <- [0, 1, 1]] <> [call "plain" 1]
          liftIO $ writeIORef (corpusFor env Medusish) emptyCorpus
          void $ liftIO $ atomically $ flushTChan events
          run calls
          run calls -- nothing is new any more
        -- it was the second sequence, which is its weight
        readIORef (corpusFor env Medusish) >>= (@?= [(2, take 3 calls)]) . corpusEntries
        corpusSize <$> readIORef env.corpusRef >>= (@?= 0)
        atomically (flushTChan events) >>= mapM_ (saveCorpusEvent env)
        map snd <$> loadTxs (dir </> "coverage") >>= (@?= [take 3 calls])
  , testCase "two finds of one sequence are two entries and one file" $
      withSystemTempDirectory "corpus" $ \dir -> do
        campaign@(env, vm, _) <- prepare "cores/Cores.sol" "Finds" Hevm $ \conf -> conf { corpusDir = Just dir }
        events <- atomically $ dupTChan env.eventQueue
        let calls = [call "plain" 1, call "branch" 7, call "plain" 2, call "branch" 9, call "plain" 3]
            run = void . callseqFrom Generated (pure ()) vm
        asWorker (rulesOf Echidna) { keep = UpToFinding } campaign $ do
          run $ [call name x | name <- ["plain", "branch"], x <- [0, 1, 1]] <> [call "plain" 1]
          liftIO $ writeIORef (corpusFor env Medusish) emptyCorpus
          void $ liftIO $ atomically $ flushTChan events
          run calls
        readIORef (corpusFor env Medusish) >>= (@?= [(2, take 2 calls), (2, take 4 calls)]) . corpusEntries
        atomically (flushTChan events) >>= mapM_ (saveCorpusEvent env)
        map snd <$> loadTxs (dir </> "coverage") >>= (@?= [take 4 calls])
  , testCase "the four ways to use the corpus" $ do
      let short = ["a1", "a2", "a3", "a4"]
          long = ["b1", "b2", "b3", "b4", "b5", "b6"]
          free n = replicate n "."
          padded names = names <> free (10 - length names)
          -- everything that 5,000 draws give, for a first entry and a second one
          shapes strategy seqLen first second = Set.fromList
            [ evalRand (layOut strategy seqLen [first, second]) (mkStdGen seed) | seed <- [1 .. 5000] ]
      shapes Head 10 short long @?= Set.fromList [padded short]
      shapes Tail 10 short long @?= Set.fromList [free (10 - n) <> drop (4 - n) short | n <- [1 .. 4]]
      shapes Splice 10 short long @?= Set.fromList
        [padded $ take n short <> drop (6 - m) long | n <- [1 .. 4], m <- [0 .. 6]]
      shapes Interleave 10 short long @?= Set.fromList
        [ padded $ concat [take 1 (drop i (take n short)) <> take 1 (drop i (take m long)) | i <- [0 .. 5]]
        | n <- [1 .. 4], m <- [0 .. 6] ]
      -- entries that do not fit are cut
      shapes Head 3 short long @?= Set.fromList [["a1", "a2", "a3"]]
      shapes Tail 3 short long @?= Set.fromList [free (3 - n) <> drop (4 - n) short | n <- [1 .. 3]]
      shapes Splice 3 short long @?= Set.fromList
        [take 3 $ take n short <> drop (6 - m) long <> free 3 | n <- [1 .. 3], m <- [0 .. 3 - n]]
  , testCase "how often each way is taken" $ do
      let draws = evalRand (replicateM 100000 $ pickStrategy 0.3) (mkStdGen 1)
          share picked = genericLength (filter picked draws) / 100000 :: Double
          -- as a part of what is expected, so that the rare ones count too:
          -- of the rarest there are some 530
          near expected got = assertBool (show (expected, got)) $ abs (expected - got) < 0.15 * expected
          weightsOfMedusa = -- fuzzing/fuzzer.go:917-924
            [ (Head, False, 800), (Tail, False, 100), (Splice, False, 200), (Interleave, False, 100)
            , (Head, True, 80), (Tail, True, 10), (Splice, True, 20), (Interleave, True, 10) ]
      near 0.3 $ share isNothing
      forM_ weightsOfMedusa $ \(strategy, changed, weight) ->
        near (0.7 * weight / 1320) $ share (== Just (strategy, changed))
      share (const True) @?= 1
      -- without a corpus everything is fresh
      evalRand (medusishBase 0 5 emptyCorpus) (mkStdGen 1) @?= (replicate 5 Fresh, False)
  , testCase "a returned value is there for the next call and gone after the sequence" $ do
      let both engine = do
            (before, during, after) <- learnedBy (rulesOf Medusish) { keep = AllCalls } engine
            -- before the first call, before the second and before the third
            during @?= [(False, False, 0), (True, False, 0), (True, False, 1)]
            after @?= before
      both Hevm
      when Evm2.available $ both FastEvm
  , testCase "an echidna worker learns at the end, from events too, and keeps it" $ do
      (before, during, (values, wholeCalls)) <- learnedBy (rulesOf Echidna) Hevm
      during @?= [(False, False, 0), (False, False, 0), (False, False, 0)]
      let new = Set.map toInteger $ values `Set.difference` fst before
      new @?= Set.fromList [1111111116, 2222222227]
      assertBool "no whole call was kept" $ wholeCalls > snd before
  , testCase "with noEvents switched off a medusish worker learns from events" $ do
      (before, during, after) <- learnedBy (rulesOf Medusish) { keep = AllCalls, learnEvents = True } Hevm
      during @?= [(False, False, 0), (True, True, 0), (True, True, 1)]
      after @?= before
  , testCase "integers by the rule of Medusa" $ do
      let big = [1000003, 2 ^ (200 :: Int) + 5]
          numbers = big <> [-7]
          dict steps = emptyDict { valueRule = MedusaValues, arithmetic = steps, integers = Set.fromList numbers }
          draws steps from signed bits = evalRand (replicateM 100000 $ medusaInt (dict steps) from signed bits) (mkStdGen 3)
          wrapped :: Bool -> Int -> Integer -> Integer
          wrapped signed bits x
            | signed && low >= 2 ^ (bits - 1) = low - 2 ^ bits
            | otherwise = low
            where low = x `mod` (2 ^ bits)
          ends signed bits = if signed then [-(2 ^ (bits - 1)), 2 ^ (bits - 1) - 1] else [2 ^ bits - 1]
          share p xs = genericLength (filter p xs) / genericLength xs :: Double
          near expected got = assertBool (show (expected, got)) $ abs (expected - got) < 0.01
      forM_ [(signed, bits) | signed <- [False, True], bits <- [8, 32, 256 :: Int]] $ \(signed, bits) -> do
        let known = Set.fromList $ wrapped signed bits <$> numbers <> ends signed bits
            plain = draws False Nothing signed bits
            lowest = if signed then -(2 ^ (bits - 1)) else 0
        assertBool "outside its type" $ all (\x -> x >= lowest && x < lowest + 2 ^ bits) $ plain <> draws True Nothing signed bits
        assertEqual "an integer of the dictionary never came" mempty $ known `Set.difference` Set.fromList plain
        -- a small type gets some of them by chance
        when (bits > 8) $ near 0.5 $ share (`Set.member` known) plain
        assertBool "one integer comes too often" $
          and [ abs (share (== x) plain - 0.5 / genericLength (Set.toList known)) < 0.01 | bits > 8, x <- Set.toList known ]
      -- with arithmetic: a quarter as they are, a quarter after one step
      let inputs = numbers <> ends False 256
          sums x = Set.fromList $ wrapped False 256 <$> concat [[x + y, x - y, x * y] | y <- inputs]
          one = Set.unions $ sums . wrapped False 256 <$> inputs
          stepped = draws True Nothing False 256
      -- a quarter of all, less those that leave the number and some divisions
      let ofOneStep = share (\x -> x `Set.member` one && x `notElem` (wrapped False 256 <$> inputs)) stepped
      assertBool (show ofOneStep) $ ofOneStep > 0.12 && ofOneStep < 0.25
      -- from a value of its own
      near 0.5 $ share (== 77) $ draws False (Just 77) False 256
  , testCase "one step of arithmetic gives the numbers that it gives in Go" $ do
      -- Worked out by hand with the operations of generator_mutational.go:116-145
      -- on Go's big.Int, whose Div and Mod leave a remainder that is never
      -- negative (Div(-7, -2) is 4), and with ConstrainIntegerToBounds.
      -- A random integer of so many bits does not come twice.
      let gives number start signed bits =
            let dict = emptyDict { valueRule = MedusaValues, arithmetic = True, integers = Set.singleton number }
                drawn = evalRand (replicateM 20000 $ medusaInt dict (Just start) signed bits) (mkStdGen 4)
            in Map.keysSet $ Map.filter (> (1 :: Int)) $ Map.fromListWith (+) $ (, 1) <$> drawn
          half = 2 ^ (255 :: Int)
          word = 2 ^ (256 :: Int)
      -- as it is; +, -, *, / and % with -7; the same with the highest number
      gives (-7) 100 False 256 @?= Set.fromList
        [100, 93, 107, word - 700, word - 14, 2, 99, 101, word - 100, 0]
      -- the same with -2, the highest and the lowest number of the type
      gives (-2) (-7) True 256 @?= Set.fromList
        [-7, -9, -5, 14, 4, 1, half - 8, half - 6, 7 - half, -1, half - 7, -half]
      -- nothing can be divided by zero: / gives 1, % leaves the number
      gives 0 100 False 64 @?= Set.fromList [100, 0, 1, 99, 101, 2 ^ (64 :: Int) - 100]
      -- a learned number keeps its sign
      let learned = learnValues (Map.singleton (AbiIntType 64) $ Set.singleton $ AbiInt 64 (-5)) (dictFor (rulesOf Medusish) emptyDict)
      learned.integers @?= Set.fromList [0, 1, 2, -1, -5]
  , testCase "values of the sources that Medusa has not leave no empty set behind" $ do
      -- the strings of the sources as bytes, which a campaign with several kinds puts there
      let bytes = AbiBytes 4 "abcd"
          known = Map.singleton (AbiBytesType 4) (Set.singleton bytes)
          dict = emptyDict { pSynthA = 1, constants = known, sourceConstants = known }
          values rules = evalRand (replicateM 100 $ genAbiValueM (dictFor rules dict) (AbiBytesType 4)) (mkStdGen 1)
      assertBool "an echidna worker does not use them" $ bytes `elem` values (rulesOf Echidna)
      assertBool "a medusish worker uses them" $ bytes `notElem` values (rulesOf Medusish)
  , testCase "waits and ether by the rule of Medusa" $ do
      (env, vm, dict) <- prepare "cores/Pays.sol" "Pays" Hevm id
      let learned = 777
          -- the known integers are this one and the highest of 64 bits
          values = dict { valueRule = MedusaValues, integers = Set.singleton (toInteger learned) }
      txs <- asWorker (rulesOf Medusish) (env, vm, values) $ replicateM 20000 $ genTx env.world vm.env.contracts
      let share p xs = genericLength (filter p xs) / genericLength xs :: Double
          near expected got = assertBool (show (expected, got)) $ abs (expected - got) < 0.02
          etherOf name = [ tx.value | tx@Tx { call = SolCall (name', _) } <- txs, name == name' ]
          (times, blocks) = unzip $ (.delay) <$> txs
      -- half are random, the others one of the two
      near 0.25 $ share (== learned) (etherOf "pays")
      near 0.25 $ share (== 2 ^ (64 :: Int) - 1) (etherOf "pays")
      near 0.5 $ share (`notElem` [learned, 2 ^ (64 :: Int) - 1]) (etherOf "pays")
      near 0.25 $ share (== learned) (etherOf "paysOrder")
      Set.fromList (etherOf "free") @?= Set.singleton 0
      near 0.25 $ share (== learned) times
      let ofRandom = [ time | time <- times, time `notElem` [0, learned, (2 ^ (64 :: Int) - 1) `mod` (env.cfg.txConf.maxTimeDelay + 1)] ]
      near 0.5 $ genericLength ofRandom / genericLength times
      -- evenly over the range
      near 0.5 $ share (< env.cfg.txConf.maxTimeDelay `div` 2) ofRandom
      assertBool "more blocks than seconds" $ and $ zipWith (<=) blocks times
      assertBool "over the limit" $ all (<= env.cfg.txConf.maxTimeDelay) times && all (<= env.cfg.txConf.maxBlockDelay) blocks
  , testCase "a sequence starts in a block of its own" $ do
      (env, vm, dict) <- prepareFile "cores/Pays.sol" 7 "Pays" Hevm id
      let delays limits = do
            let withLimits = env { cfg = env.cfg { txConf = limits env.cfg.txConf } }
            txs <- asWorker (rulesOf Medusish) (withLimits, vm, dictFor (rulesOf Medusish) dict) $ replicateM 300 $ ownMaterial >>= (`genMedusishSeq` vm.env.contracts) >>= sequence . take 2
            pure ((.delay) . head <$> txs, (.delay) . last <$> txs)
      (firsts, seconds) <- delays id
      assertBool "no wait before the first call" $ all (\(time, blocks) -> blocks >= 1 && time >= blocks) firsts
      assertBool "a wait before every other call" $ (0, 0) `elem` seconds
      -- a suite that lets no time pass keeps it so
      (still, _) <- delays $ \conf -> conf { maxTimeDelay = 0 }
      Set.fromList still @?= Set.singleton (0, 0)
  , testCase "functions are chosen as Medusa does" $ do
      campaign@(env, vm, _) <- prepareFile "cores/Properties.sol" 7 "Properties" Hevm id
      let chosenBy rules = asWorker rules campaign $
            map nameIn <$> replicateM 40000 (genTx env.world vm.env.contracts)
          nameIn tx = case tx.call of { SolCall (name, _) -> name; other -> error $ show other }
          changing = Set.fromList ["add", "take", "invariant_returnsNothing", "invariant_takes", "optimize_takes", "optimize_unsigned"]
          views = Set.fromList ["look", "same"]
          properties = Set.fromList ["invariant_true", "invariant_false", "invariant_reverts", "invariant_asserts"]
      chosen <- chosenBy $ rulesOf Medusish
      Set.fromList chosen @?= changing <> views
      -- 40 are expected
      let ofViews = length $ filter (`Set.member` views) chosen
      assertBool (show ofViews <> " calls of views") $ ofViews > 15 && ofViews < 75
      Set.fromList <$> chosenBy (rulesOf Echidna) >>= (@?= changing <> views <> properties <> Set.fromList ["optimize_n"])
      -- a contract that has only views is fuzzed with these
      let onlyViews = env.world { medusaFunctions = env.world.medusaFunctions { changing = mempty } }
      few <- asWorker (rulesOf Medusish) campaign $ replicateM 100 $ genTx onlyViews vm.env.contracts
      Set.fromList (nameIn <$> few) @?= views
  , testCase "functions named like a test are not chosen by default" $ do
      let chosen contract change = do
            campaign@(env, vm, _) <- prepareWith "cores/Properties.sol" 7 contract change
            calls <- asWorker (rulesOf Medusish) campaign $ replicateM 1000 $ genTx env.world vm.env.contracts
            pure (Set.fromList $ calledIn <$> calls, Set.map fst env.world.medusaFunctions.leftOut)
          tests conf = conf { campaignConf = conf.campaignConf { callTestFunctions = True } } :: EConfig
          listed methodFilter conf = conf { solConf = conf.solConf { methodFilter } } :: EConfig
          always = ["failed", "setUp"]
      chosen "Named" id >>= (@?= (Set.fromList ["handler"], Set.fromList $ always <> ["testOrder"]))
      chosen "Named" tests >>= (@?= (Set.fromList ["handler", "testOrder"], Set.fromList always))
      -- the list of the suite has the last word, in both directions
      chosen "Named" (listed $ Whitelist ["Named.testOrder(uint8)"]) >>= (@?= (Set.fromList ["testOrder"], mempty))
      chosen "Named" (tests . listed (Blacklist ["Named.testOrder(uint8)"])) >>= (@?= (Set.fromList ["handler"], Set.fromList always))
      -- if nothing is left there is no call, and not one of a test
      try (chosen "Named" $ listed $ Blacklist ["Named.handler()"]) >>= \case
        Left (NoCallableContracts _) -> pure ()
        other -> assertFailure $ show other
  , testCase "properties are asked after every call" $ do
      let failures contract engine kind = do
            campaign@(env, _, _) <- prepareFile "cores/Properties.sol" 7 contract engine $ \conf ->
              conf { cores = [kind], workers = Just 1, testLimit = 20000, shrinkLimit = 0 }
            fuzzAs 0 campaign
            tests <- filter didFail <$> mapM readIORef env.testRefs
            pure $ Map.fromList [ (name, reproducer) | EchidnaTest { testType = AssertionTest _ (name, _) _, reproducer } <- tests ]
          -- how many calls of add count at the end, and the last call
          ending reproducer =
            let names = reverse [ name | Tx { call = SolCall (name, _) } <- reproducer ]
            in (length $ filter (== "add") $ takeWhile (/= "take") names, take 1 names)
      forM_ (Hevm : [FastEvm | Evm2.available]) $ \engine -> do
        -- what the property that never fails writes is gone after each question
        Map.map ending <$> failures "Properties" engine Medusish >>= (@?= Map.fromList
          [("invariant_asserts", (5, ["invariant_asserts"])), ("invariant_false", (3, ["invariant_false"])), ("invariant_reverts", (4, ["invariant_reverts"]))])
        Map.keys <$> failures "Waits" engine Medusish >>= (@?= ["invariant_early"])
        -- for an echidna worker they are functions with assertions, as always
        Map.keys <$> failures "Waits" engine Echidna >>= (@?= [])
        others <- Map.keys <$> failures "Properties" engine Echidna
        filter (/= "invariant_asserts") others @?= []
  , testCase "a property that reverted leaves the assertion of its function to the others" $ when Evm2.available $ do
      campaign@(env, _, _) <- prepareFile "cores/Properties.sol" 7 "Later" FastEvm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 20000 }
      let failures = do
            tests <- filter didFail <$> mapM readIORef env.testRefs
            pure [ (how, length $ filter ((== "add") . calledIn) reproducer) | EchidnaTest { testType = AssertionTest how ("invariant_later", _) _, reproducer } <- tests ]
      fuzzAs 1 campaign
      failures >>= (@?= [(OnRevertOrFalse, 3)])
      fuzzAs 0 campaign
      failures >>= (@?= [(OnAssertion, 6), (OnRevertOrFalse, 3)])
  , testCase "a sequence ends when a test fails that had not failed" $ when Evm2.available $ do
      let adds = replicate 8 (call "add" 1) { call = SolCall ("add", [AbiUInt 8 1]) }
          callsOf rules origin = do
            campaign@(_, vm, _) <- prepareFile "cores/Properties.sol" 7 "Properties" FastEvm $ \conf -> conf { cores = [Medusish], workers = Just 1 }
            asWorker rules campaign $ replicateM 4 $ do
              before <- gets (.ncalls)
              void $ callseqFrom origin (pure ()) vm adds
              after <- gets (.ncalls)
              pure $ after - before - 1 -- the state before the first call counts too
          medusish = rulesOf Medusish
      -- one property fails after three calls, one after four and one after five
      callsOf medusish Generated >>= (@?= [3, 4, 5, 8])
      callsOf medusish { endAtFailure = False } Generated >>= (@?= [8, 8, 8, 8])
      -- the corpus is there to reach again what it reached before
      callsOf medusish StartupCorpus >>= (@?= [8, 8, 8, 8])
  , testCase "a medusish worker does the same beside a worker that found the failures first" $ when Evm2.available $ do
      let does cores others = do
            campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf ->
              conf { cores, workers = Just $ fromIntegral $ length cores, testLimit = 20000 }
            mapM_ (`fuzzAs` campaign) others
            failedBefore <- any didFail <$> traverse readIORef env.testRefs
            worker <- stateAfter 0 campaign
            corpus <- corpusEntries <$> readIORef (corpusFor env Medusish)
            failed <- any didFail <$> traverse readIORef env.testRefs
            pure (failedBefore, failed, (worker.ncallseqs, worker.totalGas, corpus))
      (_, failed, alone) <- does [Medusish] []
      assertBool "nothing failed" failed
      (failedBefore, _, beside) <- does [Medusish, Echidna] [1]
      assertBool "the other worker found no failure" failedBefore
      beside @?= alone
  , testCase "a medusish worker in a shard goes on from raw calls and functions of other shards" $ when Evm2.available $ do
      shard <- right "cluster:\n  isolated: true"
      (env, vm, dict) <- prepareWith "cores/Cores.sol" 7 "Steps" $ \conf -> conf
        { solConf = conf.solConf { methodFilter = Blacklist ["Steps.first(uint8)"] }
        , clusterConf = (\cluster -> cluster { isolated = False }) <$> shard.clusterConf
        , campaignConf = conf.campaignConf { engine = FastEvm, cores = [Medusish, Echidna], workers = Just 2, testLimit = 20000 } }
      assertBool "no shard" $ isJust env.cluster
      let raw = (call "first" 5) { call = SolCalldata $ abiCalldata "first(uint8)" $ V.fromList [AbiUInt 8 5] } :: Tx
          start = [raw, call "second" 2]
      bus <- newBroadcastTChanIO
      stateRef <- newIORef initialWorkerState
      void $ runAgent (FuzzerAgent 0 0 vm dict [("start", pure $ Just start)] 20000 stateRef True) bus env
      corpus <- map snd . corpusEntries <$> readIORef (corpusFor env Medusish)
      -- without the raw call nothing gets further than the first step
      assertBool "nothing was found behind the start corpus" $ any (\txs -> raw.call `elem` map (.call) txs && "third" `elem` map calledIn txs) corpus
      filter (("first" `elem`) . map calledIn) corpus @?= []
      corpusSize <$> readIORef env.corpusRef >>= (@?= 0)
  , testCase "sequences that add nothing leave the corpus" $ when Evm2.available $ do
      campaign@(env, vm, _) <- prepareFile "cores/Properties.sol" 7 "Properties" FastEvm $ \conf -> conf { cores = [Medusish], workers = Just 1 }
      evm2 <- maybe (assertFailure "no evm2") pure env.evm2
      judging <- newJudging
      let calls = map $ \name -> (call name 1) { call = SolCall (name, [AbiUInt 8 1]) }
          -- evm2 cannot say anything about this one
          elsewhere = [(call "add" 1) { dst = 0xdead }]
          prune sequences seed = do
            writeIORef (corpusFor env Medusish) emptyCorpus
            asWorker (rulesOf Medusish) campaign $ mapM_ keepSequence sequences
            removed <- pruneCorpus env evm2 judging Medusish vm seed
            (removed,) . map snd . corpusEntries <$> readIORef (corpusFor env Medusish)
      -- in whatever order they run
      forM_ [1 .. 20] $ \seed -> do
        -- the calls before the last one do not count: the first two stay both
        prune [calls ["add"], calls ["add", "take"], elsewhere] seed >>= (@?= ((0, 3), [calls ["add"], calls ["add", "take"], elsewhere]))
        (removed, left) <- prune [calls ["add"], calls ["add", "add"], calls ["take", "add"], calls ["take"]] seed
        removed @?= (2, 4)
        sort (map (calledIn . last) left) @?= ["add", "take"]
  , testCase "what the dictionary has at the start" $ do
      -- the constants of the source: a number, itself and negated, and no neighbours
      let source = emptySlitherInfo { constantValues = Map.singleton "C" $ Map.singleton "f"
            [AbiUInt 32 86400, AbiInt 16 (-5), AbiUInt 256 (2 ^ (255 :: Int) + 9), AbiAddress 0xabc, AbiBool True] }
      medusaConstants source @?= MedusaStart
        (Set.fromList [86400, -86400, 5, -5, 2 ^ (255 :: Int) + 9, -(2 ^ (255 :: Int)) - 9]) (Set.fromList [AbiAddress 0xabc, AbiBool True])
      -- literals: the address of a number too
      medusaLiterals mempty { numbers = Set.fromList [2 ^ (160 :: Int) + 3], strings = Set.fromList ["s"] } @?= MedusaStart
        (Set.fromList [2 ^ (160 :: Int) + 3, -(2 ^ (160 :: Int)) - 3]) (Set.fromList [AbiAddress 3, AbiString "s"])
      -- a contract, without Slither: the literals, no times, no limits of the types
      campaign@(env, vm, dict) <- prepare "cores/Planted.sol" "Planted" Hevm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2, testLimit = 200 }
      let medusish = dictFor (rulesOf Medusish) dict
          solConf = env.cfg.solConf
          planted = [0x3b7e151628aed2a6abf7158809cf4f3c762e7160f38b4da56a784d9045190cfe, 163960667679950000000000000000000000000077]
          atStart = Set.fromList $ [0, 1, 2, -1] <> planted <> map negate planted
          addresses = Set.fromList $ filter (/= forceAddr cheatCode) $
            solConf.deployer : Set.toList solConf.sender <> (forceAddr <$> Map.keys vm.env.contracts) <> map fromInteger planted
      medusish.integers @?= atStart
      Map.lookup AbiAddressType medusish.constants @?= Just (Set.map AbiAddress addresses)
      -- a value that was put there otherwise stays
      let more = dict { dictValues = Set.insert 12345678 dict.dictValues }
      (dictFor (rulesOf Medusish) more).integers @?= Set.insert 12345678 atStart
      -- in one run each worker has its own, and an echidna worker what it always had
      let sameAs expected got = do
            got.sourceConstants @?= expected.sourceConstants
            assertBool "numbers are missing" $ expected.dictValues `Set.isSubsetOf` got.dictValues
            assertBool "integers are missing" $ expected.integers `Set.isSubsetOf` got.integers
      assertBool "nothing to compare" $ Set.size dict.dictValues > 50
      stateAfter 0 campaign >>= sameAs dict . (.genDict)
      stateAfter 1 campaign >>= sameAs medusish . (.genDict)
  , testCase "the other values, and changing those of a kept call" $ do
      let own = AbiAddress 0xabc
          dict = dictFor (rulesOf Medusish) emptyDict { constants = Map.singleton AbiAddressType (Set.singleton own) }
          many action = evalRand (replicateM 100000 action) (mkStdGen 5)
          share p xs = genericLength (filter p xs) / 100000 :: Double
          between low high got = assertBool (show got) $ low < got && got < high
      dict.integers @?= Set.fromList [0, 1, 2, -1]
      between 0.94 0.96 $ share (== own) $ many (genAbiValueM dict AbiAddressType)
      between 0.49 0.51 $ share (== AbiBool True) $ many (genAbiValueM dict AbiBoolType)
      let tx = (call "f" 0) { delay = (3, 4) }
          args = [AbiUInt 256 123456, own, AbiArrayDynamic (AbiIntType 64) (V.fromList [AbiInt 64 77777, AbiInt 64 88888]), AbiBytesDynamic "abcdefgh"]
          changed = [ after | Tx { call = SolCall (_, after), delay = (3, 4) } <- many $ changeTx dict tx { call = SolCall ("f", args) } ]
          share' i = share (\after -> after !! i /= args !! i) changed
      length changed @?= 100000
      -- one of eight comes out as it was: from its own value, without a step
      between 0.08 0.095 $ share' 0
      between 0.095 0.105 $ share' 1
      -- two integers in one array
      between 0.155 0.185 $ share' 2
      between 0.05 0.105 $ share' 3
      assertBool "another length" $ all (\after -> case after !! 2 of { AbiArrayDynamic _ v -> length v == 2; _ -> False }) changed
      -- a wait and raw calldata stay as they are
      forM_ [NoCall, SolCalldata "1234"] $ \other ->
        Set.fromList (many $ changeTx dict tx { call = other }) @?= Set.singleton tx { call = other }
  , testCase "what is new for a medusish worker" $ when Evm2.available $ do
      (env, vm, _) <- prepare "cores/Cores.sol" "Steps" FastEvm $ \conf -> conf { cores = [Echidna, Medusish], workers = Just 2 }
      let new slot calls = do
            let results = runStateT (mapM (fmap snd . execTxWithCov (env.coverageSlots V.! slot)) calls) vm
            fst <$> runReaderT results env
          same = replicate 3 (call "first" 1)
      -- the first echidna worker marks the maps of the campaign
      new 0 same >>= (@?= [True, False, False])
      -- to a medusish one the same calls are new, once
      new 1 same >>= (@?= [True, False, False])
      -- and the other way round
      let other = replicate 3 (call "second" 1)
      new 1 other >>= (@?= [True, False, False])
      new 0 other >>= (@?= [True, False, False])
  , testCase "the outcome: three failures, 200,000 calls for each contract" $ when Evm2.available $
      forM_ [ (contract, failures, seed) | (contract, failures) <- [("Outcome", ["guess", "top"]), ("Sum", ["narrow"])], seed <- [1, 2, 3] ] $
       \(contract, failures, seed) -> do
        campaign@(env, _, _) <- prepareFile ("cores/" <> T.unpack contract <> ".sol") seed contract FastEvm $ \conf ->
          conf { cores = [Medusish], seqLen = 100, testLimit = 200000 }
        fuzzAs 0 campaign
        tests <- traverse readIORef env.testRefs
        let failed = [ name | test <- tests, didFail test, AssertionTest _ (name, _) _ <- [test.testType] ]
        assertEqual (T.unpack contract <> ", seed " <> show seed) failures $ sort failed
  , testCase "a new entry is evaluated in full, and those of the corpus are left alone" $ do
      campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm id
      let keeps txs = asWorker (rulesOf Medusish) campaign $ keepSequence txs
          broken = (call "first" 1) { delay = error "evaluated" }
      -- as a lazy entry, so that only evaluating all of the corpus finds the error
      writeIORef (corpusFor env Medusish) $ corpusFromList [(0, [call "first" 0, broken])]
      keeps [call "second" 2]
      corpusSize <$> readIORef (corpusFor env Medusish) >>= (@?= 2)
      try (keeps [broken]) >>= \case
        Left (ErrorCall _) -> pure ()
        Right () -> assertFailure "the new entry was not evaluated"
  , testCase "a contract made with other arguments and immutables is nothing new" $ when Evm2.available $ do
      let entries cores = do
            campaign@(env, _, _) <- prepare "cores/Maker.sol" "Maker" FastEvm $ \conf ->
              conf { cores, seqLen = 100, testLimit = 20000 }
            fuzzAs 0 campaign
            corpusSize <$> readIORef (corpusFor env $ coreOf cores 0)
      echidna <- entries []
      medusish <- entries [Medusish]
      assertBool (show (echidna, medusish)) $ medusish > 1 && medusish <= 2 * echidna
  , testCase "a build without the hash of the sources gives a warning" $ do
      build <- compileContracts defaultConfig.solConf { quiet = True } ("cores/Maker.sol" :| [])
      let Contracts contracts = build.contracts
          codes = (.runtimeCode) <$> Map.elems contracts
          -- all that is before the name of the hash
          stripped = fst . BS8.breakSubstring "\xa2\x64ipfs" <$> codes
      withoutSourceHash [Echidna, Medusish] codes @?= Nothing
      withoutSourceHash [Echidna] stripped @?= Nothing
      assertBool "no warning" $ isJust $ withoutSourceHash [Echidna, Medusish] stripped
  , testCase "two contracts that carry the same old bytecode are two" $ when Evm2.available $ do
      campaign@(env, _, _) <- prepare "cores/Carrier.sol" "Carrier" FastEvm $ \conf ->
        conf { cores = [Medusish], seqLen = 10, testLimit = 20000 }
      fuzzAs 0 campaign
      kept <- map snd . corpusEntries <$> readIORef (corpusFor env Medusish)
      -- only the contract that is made has a branch for 7
      let found = Set.fromList [ (function, x == 7) | txs <- kept, SolCall (function, [AbiUInt 8 x]) <- [(last txs).call] ]
      found @?= Set.fromList [(function, seven) | function <- ["makeC", "makeD"], seven <- [False, True]]
  , testCase "a failure that hevm does not confirm is kept with the calls that were chosen" $
      when Evm2.available $ withSolcVersion (Just (>= solcV (0,8,25))) $
        -- one of the two also compares the whole sequence with hevm
        forM_ [0, 1] $ \engineCheck -> withSystemTempDirectory "unconfirmed" $ \dir -> do
          campaign@(_, vm, _) <- prepare "basic/engines-failures.sol" "Failures" FastEvm $ \conf ->
            conf { cores = [Medusish], corpusDir = Just dir, engineCheck }
          chosenRef <- newIORef []
          let chosen choose = do
                tx <- choose
                tx <$ liftIO (modifyIORef' chosenRef (<> [tx]))
              anyNumber = call "real" . (* 5) <$> getRandomR (1, 10 ^ (9 :: Int))
              onlyInEvm2 = (call "evm2Only" 0) { call = SolCall ("evm2Only", []) }
          _ <- asWorker (rulesOf Medusish) campaign $
            callseqDeciding Generated (pure ()) vm $ map (fmap Just . chosen) [anyNumber, anyNumber, anyNumber, pure onlyInEvm2]
          expected <- readIORef chosenRef
          length expected @?= 4
          kept <- map snd <$> loadTxs (dir </> "unconfirmed")
          assertBool "nothing was kept" $ not (null kept)
          forM_ kept (@?= expected)
  , testGroup "from a config file, without Slither"
      [ testContract' "cores/Planted.sol" (Just "Planted") Nothing (Just "cores/medusish.yaml") False FuzzWorker
          [ ("the sum of two numbers of the source is not found", solved "narrow")
          , ("not all workers are medusish", \(env, _) -> corpusNull <$> readIORef env.corpusRef) ]
      | Evm2.available ]
  , testCase "without Slither the sum of two numbers of the source is found" $ when Evm2.available $
      forM_ [1, 2, 3] $ \seed -> do
        campaign@(env, _, _) <- prepareFile "cores/Planted.sol" seed "Planted" FastEvm $ \conf ->
          conf { cores = [Medusish], seqLen = 100, testLimit = 200000 }
        fuzzAs 0 campaign
        tests <- traverse readIORef env.testRefs
        assertBool ("seed " <> show seed) $ any didFail tests
  , testCase "a medusish worker fuzzes with its corpus" $ do
      campaign@(env, _, _) <- prepare "cores/Cores.sol" "Steps" Hevm $ \conf -> conf { cores = [Medusish], testLimit = 20000 }
      fuzzAs 0 campaign
      tests <- traverse readIORef env.testRefs
      assertBool "no test failed" $ any (not . null . (.reproducer)) tests
  ]
  where
  parse yaml = (\(EConfigWithUsage conf _ _) -> conf) <$> Y.decodeEither' (BS8.pack yaml)
  right yaml = either (assertFailure . show) pure (parse yaml)
  wrong yaml message = case parse yaml of
    Left e -> assertBool (show e) $ message `isInfixOf` show e
    Right _ -> assertFailure $ "accepted: " <> yaml

type Campaign = (Env, VM Concrete, GenDict)

-- | A contract of this file, deployed.
prepare :: FilePath -> Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepare path = prepareFile path 7

prepareFile :: FilePath -> Int -> Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepareFile path seed contract engine change = prepareWith path seed contract $ \conf ->
  conf { campaignConf = change conf.campaignConf { engine } }

-- | The same for tests of another mode.
prepareFor :: String -> FilePath -> Text -> Engine -> (CampaignConf -> CampaignConf) -> IO Campaign
prepareFor testMode path contract engine change = prepareWith path 7 contract $ \conf ->
  conf { solConf = conf.solConf { testMode }, campaignConf = change conf.campaignConf { engine } }

prepareWith :: FilePath -> Int -> Text -> (EConfig -> EConfig) -> IO Campaign
prepareWith path seed contract change = do
  let file = path :| []
      conf = change $ overrideQuiet defaultConfig
        { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
        , campaignConf = defaultConfig.campaignConf { engine = Hevm, seqLen = 10, shrinkLimit = 0 }
        }
  buildOutput <- compileContracts conf.solConf file
  (vm, env, dict) <- prepareContract conf file buildOutput (Just contract) seed
  pure (env, vm, dict)

-- | All events that came into this channel.
allOf :: TChan a -> IO [a]
allOf = atomically . flushTChan

-- | Fuzz with one worker, to the limit of the campaign.
fuzzAs :: Int -> Campaign -> IO ()
fuzzAs number = void . stateAfter number

-- | The same, and the state of the worker at the end.
stateAfter :: Int -> Campaign -> IO WorkerState
stateAfter number (env, vm, dict) = do
  bus <- newBroadcastTChanIO
  stateRef <- newIORef initialWorkerState
  runAgent (FuzzerAgent number number vm dict [] env.cfg.campaignConf.testLimit stateRef True) bus env
  readIORef stateRef

-- | Do something as a medusish worker with these rules.
asWorker :: Rules -> Campaign -> Worker a -> IO a
asWorker rules (env, _, dict) action = evalRandT unwrapped (mkStdGen 1)
  where
  start = initialWorkerState { genDict = dict, core = Medusish, rules } :: WorkerState
  Random unwrapped = runReaderT (evalStateT action start) env

type Worker = StateT WorkerState (ReaderT Env Random)

-- | Two modules of Echidna define the MonadThrow instance of RandT, and both
-- are visible here, so this one has its own.
newtype Random a = Random (RandT StdGen IO a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadRandom)

instance MonadThrow Random where
  throwM = Random . liftIO . throwM

-- | A call of the contract under test with one number.
call :: Text -> Integer -> Tx
call name x = Tx
  { call = SolCall (name, [AbiUInt 256 (fromInteger x)]), src = 0x10000, dst = defaultConfig.solConf.contractAddr
  , gas = defaultConfig.txConf.txGas, gasprice = 0, value = 0, delay = (0, 0) }

calledIn :: Tx -> Text
calledIn tx = case tx.call of { SolCall (name, _) -> name; _ -> "" }

flushTChan :: TChan a -> STM [a]
flushTChan channel = tryReadTChan channel >>= maybe (pure []) (\first -> (first :) <$> flushTChan channel)

-- | Run three calls that return a value, tell one and make a contract. Gives
-- the numbers and the count of whole calls in the dictionary before and
-- after, and before each call: whether the returned value is there, whether
-- the one of the event is, and how many addresses more than at the start.
learnedBy :: Rules -> Engine -> IO ((Set.Set W256, Int), [(Bool, Bool, Int)], (Set.Set W256, Int))
learnedBy rules engine = do
  campaign@(_, vm, dict) <- prepare "cores/Cores.sol" "Tells" engine id
  duringRef <- newIORef []
  let look known = (known.dictValues, sum $ length <$> known.wholeCalls)
      addresses known = maybe 0 length $ Map.lookup AbiAddressType known.constants
      looking next = do
        known <- gets (.genDict)
        let has x = x `Set.member` known.dictValues
              && maybe False (AbiUInt 256 (fromIntegral x) `Set.member`) (Map.lookup (AbiUIntType 256) known.constants)
        liftIO $ modifyIORef duringRef ((has 2222222227, has 1111111116, addresses known - addresses dict) :)
        pure next
  after <- asWorker rules campaign $ do
    void $ callseqDeciding Generated (pure ()) vm $ fmap Just . looking <$> [call "tell" 5, call "make" 0, call "make" 0]
    gets (.genDict)
  during <- readIORef duringRef
  pure (look dict, reverse during, look after)

-- | The places of a sequence that is made of these entries, by the names of
-- the calls, and a point for a fresh call.
layOut :: Strategy -> Int -> [[Text]] -> Rand StdGen [Text]
layOut strategy seqLen = evalStateT $ map name <$> arrange strategy seqLen nextEntry
  where
  nextEntry = state $ \case
    entry : others -> (map (`call` 0) entry, others)
    [] -> error "more than two entries"
  name = \case
    Kept Tx { call = SolCall (function, _) } -> function
    Kept _ -> "?"
    Fresh -> "."

-- | A hash of everything that some 300 sequences of a single plain Echidna worker leave behind:
-- the corpus, the failed tests with their calls, and how much was covered. Evm2-only feedback
-- switches are off so Hevm and FastEvm take the same calls and produce the same hash.
fingerprint :: Engine -> IO W256
fingerprint engine = do
  (env, end) <- runContract "cores/Cores.sol" (Just "Steps") conf FuzzWorker
  corpus <- corpusEntries <$> readIORef env.corpusRef
  tests <- traverse readIORef env.testRefs
  points <- readPrimVar env.coveragePoints
  edges <- readPrimVar env.coverageEdgePoints
  assertBool "too few sequences" $ end.ncallseqs >= 300
  assertBool "no sequence was kept" $ length corpus > 3
  assertBool "no test failed" $ any (not . null . (.reproducer)) tests
  pure $ keccak' $ encodeUtf8 $ T.pack $ show (corpus, (.reproducer) <$> tests, points, edges)
  where
  conf = overrideQuiet defaultConfig
    { solConf = defaultConfig.solConf { testMode = "assertion", disableSlither = True }
    , campaignConf = defaultConfig.campaignConf
        -- a single plain Echidna worker with evm2-only feedback off, so both engines take the
        -- same calls and keep their sequences in 'corpusRef'
      { cores = [], workers = Just 1, activeContracts = False, contractInteractions = False
      , smallSteps = False, knownAddresses = False, feedback = feedbackFromLegacy False False
      , engine, seed = Just 7, seqLen = 20, testLimit = 300 * 21, shrinkLimit = 0 }
    }

-- | The states of the pool
statesOf :: Env -> IO [SavedState]
statesOf env = maybe (pure []) (fmap (toList . (.states)) . readIORef) env.starts
