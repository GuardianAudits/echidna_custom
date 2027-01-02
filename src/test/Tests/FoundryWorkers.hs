-- | Workers whose calls the invariant fuzzer of Foundry chooses, see "Echidna.Foundry".
module Tests.FoundryWorkers (foundryWorkerTests) where

import Control.Concurrent (forkFinally, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay, tryReadMVar)
import Control.Concurrent.QSem (signalQSem, waitQSem)
import Control.Concurrent.STM (newBroadcastTChanIO, readTVarIO)
import Control.Exception (bracket_, finally)
import Control.Monad.Reader (runReaderT)
import Control.Monad (forM, forM_, replicateM, replicateM_, void, when)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, partition, sort)
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing, mapMaybe)
import Data.Primitive.PrimVar (readPrimVar)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import System.Directory (listDirectory)
import System.FilePath (takeExtension, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase, (@?=))

import EVM.ABI (AbiType(..), AbiValue(..))
import EVM.Types (Addr, Expr(ConcreteBuf, ConcreteStore), VM, VMResult(VMSuccess), VMType(Concrete))
import EVM.Types qualified as Evm (Contract(..), Env(..), VM(..))

import Echidna (loadInitialCorpus)
import Echidna.ABI (GenDict(..))
import Echidna.Agent.Fuzzer (FuzzerAgent(..))
import Echidna.Coverage.HitCounts (HitCountSnapshot(..), snapshotHitCounts)
import Echidna.Cluster.Minimizer (MinimizerResult(..), runMinimizer)
import Echidna.Evm2 (tellResult)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Foundry
import Echidna.HevmQueue (testsWithSecond, unsureTests, waitingFolder)
import Echidna.Shorten (candidate, firstStage, runWaiting, withThreads)
import Echidna.Test (checkETest)
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign (CampaignConf(..), CoreNumbers(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Config (EConfig(..), Env(..), corpusFor)
import Echidna.Types.Core (CoreKind(..), DictionaryLimits(..), FoundryRuns(..), HowMany(..))
import Echidna.Types.Corpus (corpusEntries)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.HevmQueue (HevmQueue(..), newHevmQueue)
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Solidity (Filter(..), SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestState(..), TestType(..), TestValue(..), didFail)
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), basicTx)
import Echidna.Types.World (World(..))
import Echidna.UI.Report (ppCampaign, ppTests, ppTroubles)
import Echidna.Unconfirmed (askHevm)
import Echidna.Config (defaultConfig)
import Tests.Cores (prepare, prepareFor, prepareWith)

foundryWorkerTests :: TestTree
foundryWorkerTests = testGroup "Foundry workers"
  [ testCase "calldata becomes a function with its arguments" $ do
      let functions = functionsOf [(here, pure ("pay", types)), (there, pure ("stop", []))]
          types = [AbiArrayDynamicType pairType, AbiIntType 96, AbiStringType, AbiBytesType 4]
          pairType = AbiTupleType $ V.fromList [AbiUIntType 8, AbiArrayDynamicType AbiAddressType]
          pair n = AbiTuple $ V.fromList [AbiUInt 8 n, AbiArrayDynamic AbiAddressType $ V.fromList [AbiAddress here, AbiAddress 0]]
          call = SolCall ("pay", [AbiArrayDynamic pairType $ V.fromList [pair 1, pair 255], AbiInt 96 (-7), AbiString "\xff\&a", AbiBytes 4 "1234"])
          calldata = calldataOf call
      decodeCall functions here calldata @?= call
      decodeCall functions there (calldataOf $ SolCall ("stop", [])) @?= SolCall ("stop", [])
      -- another contract, no such function, cut off, too long, and a number with more bits than its type
      let kept other = decodeCall functions here other @?= SolCalldata other
      decodeCall functions there calldata @?= SolCalldata calldata
      mapM_ kept ["", "abc", BS.replicate 4 0, BS.take 40 calldata, calldata <> "0", BS.take 36 calldata <> BS.replicate 32 1 <> BS.drop 68 calldata]
  , testCase "a wait goes to the call after it" $ do
      let call = tx (SolCalldata "a")
          wait = tx NoCall
      let old other = other.src == 5
      onlyCalls old [call { delay = (1, 2) }, wait { delay = (3, 4) }, wait { delay = (5, 6) }, call { delay = (7, 0) }, wait, call { src = 5, delay = (1, 1) }, call]
        @?= Just [call { delay = (1, 2) }, call { delay = (15, 10) }, call { delay = (1, 1) }]
      onlyCalls old [call, tx (SolCreate "")] @?= Nothing
  , withCores "calls of functions that are gone are left out of a start file" $ do
      (env, vm, _) <- prepare "cores/Foundry.sol" "Planted" FastEvm $ alone Foundry
      let own = (tx $ SolCall ("open", [AbiUInt 256 1])) { dst = env.cfg.solConf.contractAddr, src = 0x10000, delay = (1, 1) }
          renamed = own { call = SolCall ("reopen", [AbiUInt 256 1]) }
          view = own { call = SolCall ("secret", []), src = 0x99 }
      withCore env 0 vm 1 $ \core -> do
        importSequence core (Just [own, renamed, own]) >>= (@?= Right ())
        importSequence core (Just [renamed]) >>= (@?= Left "it has no calls")
        importSequence core (Just [view]) >>= (@?= Left "of a call that is not one of its own: secret() from 0x0000000000000000000000000000000000000099")
        beginRun core >>= assertBool "the core failed" . isJust
        nextCall core >>= \case { Just first -> first.delay @?= (1, 1); _ -> assertFailure "no call" }
  , testCase "functions and events as the core gets them" $ do
      (env, vm, _) <- prepare "cores/Foundry.sol" "Declared" Hevm $ alone Foundry
      targets <- targetsOf env vm
      let (json, texts) = partition ("{" `T.isPrefixOf`) (foldMap snd targets.chosen)
      -- a function that takes an enum is given as the compiler wrote it
      assertBool (show json) $ length json == 1 && all (\part -> any (part `T.isInfixOf`) json) ["\"name\":\"pay\"", "\"stateMutability\":\"payable\"", "\"internalType\":\"enum "]
      sort texts @?=
        [ "event Moved(address indexed,uint256)"
        , "event Raw(bytes32) anonymous"
        , "function look() returns (uint256)"
        , "function many(bytes4,string,bool[2][]) returns ((uint256,address[]))"
        , "function plain(uint8,int96)"
        ]
  , withCores "calls of the core are functions with arguments" $ do
      (env, vm, _) <- prepare "cores/Foundry.sol" "Declared" FastEvm $ alone Foundry
      evm2 <- maybe (assertFailure "no evm2") pure env.evm2
      made <- withCore env 0 vm 7 $ \core -> replicateM 300 $ do
        beginRun core >>= assertBool "the core failed" . isJust
        calls <- replicateM env.cfg.campaignConf.seqLen $ do
          call <- nextCall core >>= \case { Just chosen -> pure chosen; _ -> assertFailure "no call" }
          call <$ tellResult evm2 (env.coverageSlots V.! 0) (VMSuccess $ ConcreteBuf "")
        calls <$ endRun core
      let calls = concat made
      [ calldata | Tx { call = SolCalldata calldata } <- calls ] @?= []
      Set.fromList [ name | Tx { call = SolCall (name, _) } <- calls ] @?= Set.fromList ["plain", "pay", "many", "look"]
      Set.fromList ((.src) <$> calls) @?= env.world.senders
      assertBool "no call sends ether" $ any ((> 0) . (.value)) calls
      assertBool "too much ether" $ all ((<= env.cfg.txConf.maxValue) . (.value)) calls
      assertBool "too long a wait" $ all (\tx' -> fst tx'.delay <= env.cfg.txConf.maxTimeDelay && snd tx'.delay <= env.cfg.txConf.maxBlockDelay) calls
      assertBool "always the same waits" $ Set.size (Set.fromList $ (.delay) <$> calls) > 1000
  , withCores "an argument that is an enum gets only values that the enum has" $ do
      (env, vm, _) <- prepare "cores/Foundry.sol" "TakesEnums" FastEvm $ alone Foundry
      targets <- targetsOf env vm
      [ text | text <- foldMap snd targets.chosen, not ("{" `T.isPrefixOf` text) ] @?= ["function other(uint8)"]
      evm2 <- maybe (assertFailure "no evm2") pure env.evm2
      calls <- withCore env 0 vm 7 $ \core -> fmap concat $ replicateM 20 $ do
        beginRun core >>= assertBool "the core failed" . isJust
        made <- replicateM env.cfg.campaignConf.seqLen $ do
          call <- nextCall core >>= \case { Just chosen -> pure chosen; _ -> assertFailure "no call" }
          call <$ tellResult evm2 (env.coverageSlots V.! 0) (VMSuccess $ ConcreteBuf "")
        made <$ endRun core
      let kinds = Set.fromList $ [ kind | Tx { call = SolCall ("set", [AbiUInt 8 kind, _, _]) } <- calls ]
            <> [ kind | Tx { call = SolCall ("orders", [AbiArrayDynamic _ orders]) } <- calls, AbiTuple fields <- toList orders, AbiUInt 8 kind : _ <- [toList fields] ]
      kinds @?= Set.fromList [0, 1, 2]
      Set.fromList [ size | Tx { call = SolCall ("set", [_, AbiUInt 8 size, _]) } <- calls ] @?= Set.fromList [0, 1]
      assertBool "the others are numbers" $ Set.size (Set.fromList [ n | Tx { call = SolCall (_, args) } <- calls, AbiUInt 8 n <- [last args] ]) > 50
  , withCores "constants of the source are arguments of their own type" $ do
      (env, vm, _) <- prepare "cores/Literals.sol" "Literals" FastEvm $ alone Foundry
      calls <- withCore env 0 vm 7 $ \core -> do
        beginRun core >>= assertBool "the core failed" . isJust
        evm2 <- maybe (assertFailure "no evm2") pure env.evm2
        replicateM env.cfg.campaignConf.seqLen $ do
          call <- nextCall core >>= \case { Just chosen -> pure chosen; _ -> assertFailure "no call" }
          call <$ tellResult evm2 (env.coverageSlots V.! 0) (VMSuccess $ ConcreteBuf "")
      let arguments = [ args | Tx { call = SolCall ("takes", args) } <- calls ]
          share value = length (filter (value `elem`) arguments) * 100 `div` length arguments
      -- by chance not one of a million
      assertBool "the greatest uint24" $ share (AbiUInt 24 $ 2 ^ (24 :: Int) - 1) > 10
      assertBool "the address" $ share (AbiAddress 0xdeadbeef) > 5
  , withCores "finds a failure behind a constant, a stored value and a kept sequence" $
      forM_ [1 .. 5] $ \seed -> finds "assertion" "Planted" seed failures ["tell"]
  , withCores "a seed gives the same campaign twice" $ do
      let campaign = do
            (env, state) <- fuzzed "Planted" 3 10000 id
            (state.coreNumbers,,) <$> (corpusEntries <$> readIORef (corpusFor env Foundry)) <*> covered env
      first <- campaign
      campaign >>= (@?= first)
  , withCores "the corpus covers for an echidna worker what it covered for the core" $ do
      (env, _) <- fuzzed "Planted" 3 10000 id
      corpus <- map snd . corpusEntries <$> readIORef (corpusFor env Foundry)
      assertBool "too few sequences" $ length corpus > 2
      (again, _) <- replayed Echidna "Planted" corpus
      covered again >>= \n -> covered env >>= (@?= n)
  , withCores "a core learns from the corpus of another campaign" $ do
      (env, _) <- fuzzed "Planted" 3 10000 id
      corpus <- map snd . corpusEntries <$> readIORef (corpusFor env Foundry)
      (again, state) <- replayed Foundry "Planted" corpus
      covered again >>= \(points, edges) -> covered env >>= \(points', edges') ->
        assertBool "something is not covered" $ points >= points' && edges >= edges'
      ((.files) <$> state.coreNumbers, (.filesLeft) <$> state.coreNumbers) @?= (Just $ length corpus, Just 0)
      assertBool "nothing was kept" $ maybe False ((> 1) . (.sequences)) state.coreNumbers
  , withCores "slots that setUp only read belong to the state of foundry workers" $
      forM_ [(True, Foundry, [0, 1, 2]), (False, Foundry, [0, 1, 2]), (True, Echidna, [2])] $ \(coverageEnabled, kind, slots) -> do
        (_, vm, _) <- prepare "cores/Foundry.sol" "ReadsSlots" FastEvm $ \conf -> (alone kind conf) { coverageEnabled }
        sort [ Map.toList stored | contract <- Map.elems vm.env.contracts, ConcreteStore stored <- [contract.storage], Map.size stored > 0 ]
          @?= [[ (slot, if slot == 2 then 7 else 0) | slot <- slots ]]
  , withCores "all workers get the start corpus, and later finds only with foundrySharesFinds" $ do
      (found, _) <- fuzzed "Planted" 3 10000 id
      corpus <- map snd . corpusEntries <$> readIORef (corpusFor found Foundry)
      forM_ [True, False] $ \foundrySharesFinds -> do
        (env, vm, dict) <- prepare "cores/Foundry.sol" "Planted" FastEvm $ \conf ->
          (alone Foundry conf) { workers = Just 2, shrinkLimit = 0, foundrySharesFinds }
        -- one after the other: what the first one finds waits for the second
        states <- forM [(0, take 1 corpus), (1, corpus)] $ \(number, files) ->
          workAs number env vm dict { defSeed = 1 } [ ("", pure $ Just txs) | txs <- files ] 5000
        let numbers = mapMaybe (.coreNumbers) states
        [ (n.files, n.filesLeft) | n <- drop 1 numbers ] @?= [(length corpus, 0)]
        [ (n.passedOn > 0, n.received > 0) | n <- numbers ] @?= [(foundrySharesFinds, False), (False, foundrySharesFinds)]
  , withCores "echidna workers beside foundry workers do what they do alone" $ do
      let campaign cores numbers = do
            (env, vm, dict) <- prepare "cores/Foundry.sol" "Planted" FastEvm $ \conf ->
              (alone Echidna conf) { cores, sourceNumbers = Just False, workers = Just 6, shrinkLimit = 0 }
            states <- forM numbers $ \number -> workAs number env vm dict { defSeed = 1 } [] 3000
            corpus <- corpusEntries <$> readIORef env.corpusRef
            pure ([ (state.genDict.defSeed, state.ncalls, state.totalGas) | state <- states ], corpus)
      mixed <- campaign [Echidna, Foundry] [0 .. 5]
      (states, corpus) <- campaign [] [0 .. 2]
      map (\(seed, _, _) -> seed) states @?= [1, 2, 3]
      [ state | (n, state) <- zip [0 :: Int ..] (fst mixed), even n ] @?= states
      snd mixed @?= corpus
      assertBool "nothing was kept" $ not (null corpus)
  , withCores "a call that hevm runs is new to echidna and medusish workers when only foundry workers had it" $
      forM_ [Echidna, Medusish] $ \kind -> do
        (env, vm, dict) <- prepare "cores/Foundry.sol" "ForHevm" FastEvm $ \conf ->
          (alone kind conf) { cores = [kind, Foundry], workers = Just 2, shrinkLimit = 0 }
        -- hevm runs a call that vm.assume ends, and up to there both cover the same
        let ended n = (tx $ SolCall ("assumed", [AbiUInt 8 n])) { dst = env.cfg.solConf.contractAddr, src = 0x10000, gas = env.cfg.txConf.txGas }
        void $ workAs 1 env vm dict [] 3000
        void $ workAs 0 env vm dict [ (show n, pure $ Just [ended n]) | n <- [1, 2] ] 1
        kept <- map snd . corpusEntries <$> readIORef (corpusFor env kind)
        [ txs | txs@[_] <- kept ] @?= [[ended 1]]
  , withCores "the report says for each failure which kinds of workers found it" $
      forM_ [[0, 1], [1, 0]] $ \order -> forM_ [WholeRuns, StepByStep] $ \foundryRuns -> do
        (env, vm, dict) <- prepare "cores/Foundry.sol" "TwoFailures" FastEvm $ \conf ->
          (alone Echidna conf) { cores = [Echidna, Foundry], workers = Just 2, shrinkLimit = 0, foundryRuns }
        states <- forM order $ \number -> workAs number env vm dict [] 5000
        report <- lines <$> runReaderT (ppCampaign states) env
        let found = [ words line | line <- report, "Found by: " `isPrefixOf` line ]
        sort [ (test, sort $ filter (`elem` ["echidna", "foundry"]) kinds) | _ : _ : test : kinds <- found ]
          @?= [("check(uint8):", ["echidna", "foundry"]), ("invariant_small():", ["echidna", "foundry"])]
        [ line | line <- report, "Failures found by: " `isPrefixOf` line ] @?= ["Failures found by: only echidna 0, only foundry 0, several 2"]
  , withCores "the core hears of every call once, also of those that hevm runs" $ do
      (env, state) <- fuzzed "ForHevm" 1 5000 id
      notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
      let refused = sum [ n | (what, n) <- Map.toList notes, "evm2: call given to hevm" `isPrefixOf` what ]
      assertBool ("too few calls in hevm: " <> show notes) $ refused > 500
      -- one more for the state at the start of each sequence
      (.calls) <$> state.coreNumbers @?= Just (state.ncalls - state.ncallseqs)
      failures env >>= (@?= ["boom"])
  , withCores "learns what a function returned and what an event said" $
      finds "assertion" "Tickets" 1 (fmap sort . failures) ["useBought", "useSold"]
  , withCores "two failures, the second only after the first, each shrunk to its calls" $
      forM_ [1 .. 3] $ \seed -> finds "assertion" "Failures" seed callsOf
        [("AssertionFailed(..)", ["first"]), ("first", ["first"]), ("second", ["first", "second"])]
  , withCores "the same as failures of properties" $
      finds "property" "Failures" 1 callsOf [("echidna_first", ["first"]), ("echidna_second", ["first", "second"])]
  , withCores "a failure says who found it and in which file" $
      forM_ [([Foundry], Just "foundry worker, "), ([Echidna], Just "echidna worker, "), ([], Nothing)] $ \(cores, who) -> do
        let foundWith corpus limit = do
              (env, vm, dict) <- prepare "cores/Foundry.sol" "ForHevm" FastEvm $ \conf -> (alone Foundry conf) { cores }
              void $ agent env vm dict corpus limit
              tests <- traverse readIORef env.testRefs
              pure [ test.foundHow | test <- tests, didFail test, AssertionTest _ ("boom", _) _ <- [test.testType] ]
            call name n = (tx $ SolCall (name, [AbiUInt 256 n])) { src = 0x10000, dst = defaultConfig.solConf.contractAddr, gas = defaultConfig.txConf.txGas }
            files = [("broken.txt", Nothing), ("creates.txt", Just [tx $ SolCreate ""]), ("waits.txt", Just [tx NoCall]), ("boom.txt", Just [call "text" (10 ^ (60 :: Int)), call "boom" 1])]
        foundWith (fmap pure <$> files) 1 >>= (@?= [(<> "replaying boom.txt") <$> who])
        foundWith [] 5000 >>= (@?= [(<> "new sequence") <$> who])
  , withCores "runs begin at states of earlier runs, and hevm ends every whole sequence the same way" $ do
      (env, vm, dict) <- prepare "cores/Foundry.sol" "Deep" FastEvm $ \conf -> (alone Foundry conf) { engineCheck = 1, shrinkLimit = 0 }
      state <- agent env vm dict { defSeed = 1 } [] 60000
      notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
      let checked what = sum [ n | (note, n) <- Map.toList notes, ("evm2: sequences checked in hevm, " <> what) `isPrefixOf` note ]
      checked "DIFFERENT" @?= 0
      checked "same" @?= state.ncallseqs
      assertBool "no saved states" $ maybe False ((> 1) . (.savedStates)) state.coreNumbers
      -- of the calls before a saved state none was made again
      (.calls) <$> state.coreNumbers @?= Just (state.ncalls - state.ncallseqs)
      failures env >>= (@?= ["deep"])
      tests <- traverse readIORef env.testRefs
      let long = [ test.reproducer | test <- tests, didFail test ]
      assertBool "a failure without the calls before the saved state" $ all ((> 110) . length) long
      -- both kinds of workers replay such a sequence whole when they start
      forM_ [Foundry, Echidna] $ \kind -> replayed kind "Deep" long >>= failures . fst >>= (@?= ["deep"])
  , testCase "what Foundry does not call is left out, views only beside an echidna worker" $ do
      let views = ["look", "fixtureAmount"]
      forM_ [([Foundry], Nothing, []), ([Foundry], Just False, views), ([Echidna, Foundry], Nothing, views)] $ \(cores, foundryCallsViews, more) -> do
        (env, vm, _) <- prepare "cores/Foundry.sol" "Reserved" Hevm $ \conf -> conf { cores, foundryCallsViews }
        targets <- targetsOf env vm
        sort targets.leftOut @?= sort (["setUp", "IS_TEST", "testLook", "invariant_small", "invariant_view"] <> more)
        length (concat [ toList signatures | (_, signatures) <- targets.callable ]) @?= 8
        targets.writes @?= ["invariant_small"]
  , testCase "functions named like a test are called only with callTestFunctions, other names always" $
      forM_ [(False, []), (True, ["testOrder"])] $ \(callTestFunctions, more) -> do
        (env, vm, _) <- prepare "cores/Foundry.sol" "Handlers" Hevm $ \conf -> conf { cores = [Echidna, Foundry], callTestFunctions }
        targets <- targetsOf env vm
        namesOf targets @?= sort (["invariantReset", "openOrder"] <> more)
        env.world.invariants @?= Set.fromList [("invariant_small", [])]
  , testCase "a list of functions wins: all of it is called and nothing else, not even asked" $ do
      let listed conf = conf
            { solConf = conf.solConf { methodFilter = Whitelist ["Handlers.testOrder(uint8)", "Handlers.openOrder(uint8)"] }
            , campaignConf = conf.campaignConf { cores = [Echidna, Foundry] } }
      (env, vm, _) <- prepareWith "cores/Foundry.sol" 7 "Handlers" listed
      targets <- targetsOf env vm
      namesOf targets @?= ["openOrder", "testOrder"]
      env.world.invariants @?= mempty
  , withCores "invariants are asked after every call, and are the last one of the failing sequence" $
      finds "assertion" "Reserved" 1 callsOf [("invariant_small", ["add", "invariant_small"]), ("invariant_view", ["add", "invariant_view"])]
  , withCores "outside a test contract of Foundry only invariant_* is asked, the rest are calls" $
      finds "assertion" "Handlers" 1 callsOf [("invariantReset", ["openOrder", "invariantReset"]), ("invariant_small", ["openOrder", "invariant_small"])]
  , withCores "another revert of an invariant is a failure only with foundryInvariantReverts" $
      forM_ [(False, []), (True, ["invariant_share"])] $ \(on, failed) -> do
        (env, _) <- fuzzed "Divides" 1 5000 $ \conf -> conf { foundryInvariantReverts = on }
        failures env >>= (@?= failed)
        tests <- traverse readIORef env.testRefs
        report <- runReaderT (ppTests tests) env
        assertBool report $ on == ("No assertion failed, the invariant reverted: Panic" `isInfixOf` report)
  , withCores "a failed assertion is not called another revert" $ do
      (env, _) <- fuzzed "Reserved" 1 1000 $ \conf -> conf { foundryInvariantReverts = True }
      tests <- traverse readIORef env.testRefs
      report <- runReaderT (ppTests tests) env
      failures env >>= (@?= ["invariant_small", "invariant_view"]) . sort
      assertBool report $ not ("the invariant reverted" `isInfixOf` report)
  , withCores "an interval of 0 asks them only after the last call" $ do
      (env, _) <- fuzzed "Reserved" 1 1000 $ \conf -> conf { foundryCheckInterval = 0, shrinkLimit = 0 }
      tests <- traverse readIORef env.testRefs
      let long = [ length test.reproducer | test <- tests, didFail test ]
      length long @?= 2
      assertBool ("before the end of a sequence: " <> show long) $ all ((== 1) . (`mod` 100)) long
  , withCores "the minimizer of a cluster takes a sequence of five run lengths" $ do
      (env, vm, _) <- prepare "cores/Foundry.sol" "Deep" FastEvm $ alone Foundry
      let call name args = basicTx name args 0x10000 env.cfg.solConf.contractAddr 10000000 (1, 1)
          txs = [ call "step" [AbiUInt 8 (if n `mod` 3 == 0 then 1 else 4)] | n <- [1 .. 499 :: Int] ] <> [call "deep" []]
      (result, used) <- runReaderT (runMinimizer 2000 vm txs 499) env
      case result of
        Shortened { txs = short } -> assertBool (show (length short, used)) $ length short < 300 && used <= 2000
        NotMinimized why -> assertFailure (show (why, used))
  , testCase "the workers that begin at saved states are spread" $
      [ [ place | place <- [0 .. count - 1], usesSavedStates wanted count place ]
      | (wanted, count) <- [(SoManyWorkers n, 4) | n <- [0 .. 5]] <> [(SoManyWorkers 3, 8), (SoManyWorkers 1, 1), (SoManyWorkers 0, 1)] <> [(ShareOfWorkers 0.5, n) | n <- [1 .. 4]] <> [(ShareOfWorkers 1, 3)] ]
        @?= [[], [0], [0, 2], [0, 2, 3], [0 .. 3], [0 .. 3], [0, 3, 6], [0], [], [0], [0], [0, 2], [0, 2], [0 .. 2]]
  , withCores "without saved states every run begins after setUp" $ do
      (env, state) <- fuzzed "Deep" 1 20000 $ \conf -> conf { foundrySavedStates = SoManyWorkers 0 }
      (.savedStates) <$> state.coreNumbers @?= Just 0
      failures env >>= (@?= [])
  , withCores "the time of a reverted call stays for the next one, if wanted" $
      forM_ [(True, ["high", "late", "later"]), (False, [])] $ \(foundryKeepsTimeOfReverts, wanted) -> do
        (env, vm, dict) <- prepare "cores/Foundry.sol" "Clock" FastEvm $ \conf ->
          (alone Foundry conf) { foundryKeepsTimeOfReverts, shrinkLimit = 500, testLimit = 20000 }
        void $ agent env vm dict { defSeed = 1 } [] 20000
        failures env >>= (@?= wanted) . sort
        -- it is in the waits of the sequence, so hevm has confirmed these
        tests <- traverse readIORef env.testRefs
        let long call = fst call.delay > env.cfg.txConf.maxTimeDelay || snd call.delay > env.cfg.txConf.maxBlockDelay
        [ any long test.reproducer | test <- tests, didFail test ] @?= [ True | _ <- wanted ]
  , withCores "whole runs in Rust keep that time too, and hevm confirms what fails" $
      -- without waits the core leaves reverted calls out of the way to a saved state
      forM_ [(ways, keeps, waits) | ways <- [StepByStep, WholeRuns], keeps <- [True, False], waits <- [True, False]] $ \(foundryRuns, foundryKeepsTimeOfReverts, waits) -> do
        (env0, vm, dict) <- prepare "cores/Foundry.sol" "Passing" FastEvm $ \conf ->
          (alone Foundry conf) { foundryKeepsTimeOfReverts, foundryRuns, foundryBatch = Just 100, shrinkLimit = 100, testLimit = 60000 }
        let env = if waits then env0 else env0 { cfg = env0.cfg { txConf = env0.cfg.txConf { maxTimeDelay = 0, maxBlockDelay = 0 } } }
        void $ agent env vm dict { defSeed = 1 } [] 60000
        failed <- sort <$> failures env
        if foundryKeepsTimeOfReverts then failed @?= ["high", "invariant_now", "invariant_seen", "lastOne", "late", "row"]
          else assertBool (show failed) $ not $ any (`elem` failed) ["high", "row"]
        notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
        [ note | note <- Map.keys notes, any (`isPrefixOf` note) ["evm2: a run of a foundry worker ends differently", "evm2: sequences checked in hevm, DIFFERENT"] ] @?= []
  , withCores "the invariants are asked at the time that a reverted call left, if wanted" $
      -- after the last call and between two calls
      forM_ [(ways, keeps, at) | ways <- [StepByStep, WholeRuns], keeps <- [True, False], at <- [("OnlyThen", 1), ("Between", 20)]] $ \(foundryRuns, foundryKeepsTimeOfReverts, (contract, seqLen)) -> do
        (env, vm, dict) <- prepare "cores/Foundry.sol" contract FastEvm $ \conf ->
          (alone Foundry conf) { seqLen, foundryKeepsTimeOfReverts, foundryRuns, foundryBatch = Just 100, testLimit = 20000 }
        state <- agent env vm dict { defSeed = 1 } [] 20000
        failures env >>= (@?= [ "invariant_now" | foundryKeepsTimeOfReverts ])
        (.calls) <$> state.coreNumbers @?= Just (state.ncalls - state.ncallseqs)
  , withCores "the way to a saved state has the time of reverted calls, if wanted" $
      forM_ [(True, [(107, 1000)]), (False, [(7, 0)])] $ \(foundryKeepsTimeOfReverts, waits) -> do
        (env, vm, _) <- prepare "cores/Foundry.sol" "Passing" FastEvm $ \conf -> (alone Foundry conf) { foundryKeepsTimeOfReverts }
        let call name seconds = (basicTx name [] 0x10000 env.cfg.solConf.contractAddr 1000000 (seconds, 0)) :: Tx
        saved <- withCore env 0 vm 1 $ \core -> core.playAhead [call "ahead" 3, call "save" 4]
        ((.delay) <$> saved.calls) @?= waits
  , testCase "such time does not pile up in sequences that are kept again and again" $
      forM_ [(0, 100), (100, 7), (100, 1000)] $ \(limit, time) -> do
        let waits = take 1000 $ iterate (longer limit time) (limit `div` 2)
        waits !! 1 @?= limit `div` 2 + time
        assertBool "too long" $ maximum waits <= limit + time
  , withCores "a call that hevm cannot run ends no worker" $
      forM_ [(FastEvm, [Foundry]), (FastEvm, []), (Hevm, [])] $ \(engine, cores) -> do
        (env, vm, dict) <- prepare "cores/Foundry.sol" "Impossible" engine $ \conf -> (alone Foundry conf) { cores, shrinkLimit = 0 }
        state <- agent env vm dict { defSeed = 1 } [] 5000
        stopped <- readIORef env.hevmStopped
        assertBool ("only " <> show stopped <> " calls") $ stopped > 100
        forM_ state.coreNumbers $ \numbers -> numbers.calls @?= state.ncalls - state.ncallseqs
        ppTroubles env [state, state { workerId = 3, diedOf = Just "no memory" }]
          >>= (@?= ", calls hevm cannot run: " <> show stopped <> ", DEAD WORKERS: 3 (no memory)")
  , withCores "makes a value large" $ do
      let large env = do
            values <- traverse (fmap (.value) . readIORef) env.testRefs
            pure $ or [ n > 2 ^ (63 :: Int) | IntValue n <- values ]
      finds "optimization" "Raise" 1 large True
  , withCores "contracts that destroy themselves" $ do
      (env, state) <- fuzzed "Selfdestructs" 1 20000 id
      (.calls) <$> state.coreNumbers @?= Just (state.ncalls - state.ncallseqs)
      failures env >>= (@?= ["many"])
  , withCores "a failure that hevm does not confirm is kept, and no test fails" $
      withSystemTempDirectory "unconfirmed" $ \dir -> do
        (env, vm, dict) <- prepare "basic/engines-failures.sol" "Failures" FastEvm $ \conf -> (alone Foundry conf) { corpusDir = Just dir }
        void $ agent env vm dict [] 3000
        failed <- failures env
        assertBool "a failure that only evm2 sees" $ "evm2Only" `notElem` failed
        assertBool "the real failure is missing" $ "real" `elem` failed
        notes <- filter ((== ".md") . takeExtension) <$> listDirectory (dir </> "unconfirmed")
        assertBool "it was not kept" $ not (null notes)
  , withCores "the limits of the dictionary reach the core" $ do
      let campaign contract limits = do
            (_, state) <- fuzzed contract 5 3000 $ \conf -> conf { foundryDictionary = limits }
            numbers <- maybe (assertFailure "no core") pure state.coreNumbers
            pure ((numbers.inDictionary, numbers.addresses), state.logicalCoverage)
          forge = DictionaryLimits Nothing Nothing Nothing
      ((values, _), calls) <- campaign "Planted" forge
      ((fewer, _), _) <- campaign "Planted" forge { values = Just 1 }
      assertBool ("values: " <> show (fewer, values)) $ fewer < values
      (_, others) <- campaign "Planted" forge { literals = Just 1 }
      assertBool "the literals are the same" $ others /= calls
      ((_, addresses), _) <- campaign "Addresses" forge
      ((_, fewerAddresses), _) <- campaign "Addresses" forge { addresses = Just 1 }
      assertBool ("addresses: " <> show (fewerAddresses, addresses)) $ fewerAddresses < addresses
  , withCores "whole runs in Rust do the same as single steps, and count the same" $
      forM_ (((, id) <$> ["Planted", "ForHevm", "Deep", "Selfdestructs", "Declared", "Reserved", "Divides", "Failures", "Tickets", "Impossible"])
        <> [("Reserved", \conf -> conf { foundryCheckInterval = n }) | n <- [0, 7]]
        -- a test that has failed must not keep the others from it
        <> [(contract, \conf -> conf { foundryInvariantReverts = True }) | contract <- ["Reserved", "Divides"]]
        <> [(contract, \conf -> conf { foundryKeepsTimeOfReverts = True }) | contract <- ["Clock", "Passing"]]) $ \(contract, change) -> do
        let campaign foundryRuns foundryBatch = do
              (env, state) <- fuzzed contract 5 8000 $ \conf -> (change conf) { foundryRuns, foundryBatch, engineCheck = 20 }
              corpus <- corpusEntries <$> readIORef (corpusFor env Foundry)
              (points, edges) <- covered env
              failed <- failures env
              hits <- Map.map (\counts -> (counts.execs, counts.failedExecs, counts.incomplete)) <$> snapshotHitCounts env.coverageSlots
              notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
              let numberOf what = sum [ n | (note, n) <- Map.toList notes, what `isPrefixOf` note ]
              pure ( ( (state.ncalls, state.ncallseqs, state.totalGas), state.coreNumbers, state.logicalCoverage
                     , corpus, (points, edges), sort failed, hits )
                   , numberOf )
            stayed = "evm2: runs of foundry workers that stayed in Rust"
            -- evm2 refuses a call in nearly every run of these
            refusing = contract `elem` ["ForHevm", "Selfdestructs", "Impossible", "Clock"]
        ((calls, numbers, logic, corpus, points, failed, hits), _) <- campaign StepByStep Nothing
        -- With no time for a batch every run is still open when one ends, and may come
        -- back in a later one. With both ways also those with a refused call begin in Rust.
        forM_ [("as always", WholeRuns, Nothing), ("whole runs", WholeRuns, Just 100), ("no time", WholeRuns, Just 0), ("both ways", BothWays, Nothing)] $ \(way, foundryRuns, foundryBatch) -> do
          ((calls', numbers', logic', corpus', points', failed', hits'), numberOf) <- campaign foundryRuns foundryBatch
          let whichRun = T.unpack contract <> ", " <> way <> ": "
              same what one two = assertBool (whichRun <> "not the same " <> what) $ one == two
          assertEqual whichRun calls calls'
          assertEqual whichRun numbers numbers'
          same "logical coverage" logic logic'
          same "corpus" corpus corpus'
          assertEqual whichRun points points'
          assertEqual whichRun failed failed'
          same "line hits" hits hits'
          assertEqual whichRun 0 $ numberOf "evm2: DIFFERENT"
          assertEqual whichRun 0 $ numberOf "evm2: a run of a foundry worker ends differently"
          let used = numberOf $ if foundryRuns == BothWays then "evm2: runs compared, in Rust and here" else stayed
          assertBool (whichRun <> "only " <> show used <> " in Rust") $ refusing || used > if foundryBatch == Nothing && foundryRuns == WholeRuns then 0 else 20
  , testCase "shortening tries groups of calls, then single ones" $ do
      let calls = [ (tx NoCall) { call = SolCall (T.pack $ show n, []) } | n <- [1 .. 300 :: Int] ]
          needed = [ (calls !! n).call | n <- [2, 170, 171, 299] ]
          fails txs = all (`elem` ((.call) <$> txs)) needed
          go tries txs stage = case candidate txs stage of
            Nothing -> (tries :: Int, (.call) <$> txs)
            Just (shorter, next) -> go (tries + 1) (if fails shorter then shorter else txs) next
          (used, left) = go 0 calls (firstStage calls)
      left @?= needed
      assertBool (show used <> " attempts") $ used < 60
  , withCores "hevm does not confirm what evm2 made shorter: the last confirmed sequence stays" $
      withSystemTempDirectory "shorter" $ \dir -> do
        (env, vm, dict) <- prepare "basic/engines-failures.sol" "Shorter" FastEvm $ \conf ->
          (alone Foundry conf) { corpusDir = Just dir, shrinkLimit = 100 }
        void $ agent env vm dict [] 3000
        tests <- filter ((== "after_") . nameOfTest) <$> traverse readIORef env.testRefs
        case tests of
          [test] -> do
            test.state @?= Solved
            assertBool "the call that hevm needs is gone" $ SolCall ("step", []) `elem` ((.call) <$> test.reproducer)
            (_, answer) <- askHevm env vm test.reproducer (fmap fst . checkETest test)
            answer @?= Right (BoolValue False)
          _ -> assertFailure "no such test"
        notes <- filter ((== ".md") . takeExtension) <$> listDirectory (dir </> "unconfirmed")
        texts <- traverse (readFile . ((dir </> "unconfirmed") </>)) notes
        assertBool "no note about it" $ any ("does not confirm the shorter sequence" `isInfixOf`) texts
  , withCores "when hevm refuses the failure that waits, it runs the next one of the same test" $
      forM_ [Foundry, Medusish] $ \kind -> withSystemTempDirectory "second" $ \dir -> do
        (env0, vm, dict) <- prepare "basic/engines-failures.sol" "Twice" FastEvm $ \conf -> (alone kind conf) { corpusDir = Just dir }
        queue <- newHevmQueue
        let env = env0 { hevmQueue = Just queue }
            files = listDirectory (dir </> waitingFolder)
            wait = testsWithSecond env >>= \found -> when (null found) $ threadDelay 5000 >> wait
            allSlots act = replicateM_ 2 $ act queue.hevmSlots
        end <- newEmptyMVar
        -- After these the worker runs itself what waits for hevm. It cannot while this thread has
        -- both slots, so all of it still waits when the test looks, however fast the worker is
        bracket_ (allSlots waitQSem) (allSlots signalQSem) $ do
          void $ forkFinally (void $ work env vm dict [ ("", pure $ Just [basicTx "some" [AbiUInt 256 x] 0x10000 env.cfg.solConf.contractAddr 1000000 (0, 0)]) | x <- [1, 1, 2] ] 1) (putMVar end)
          timeout 60_000_000 wait >>= (@?= Just ())
          failures env >>= (@?= [])
          files >>= assertBool "a sequence that waits has no file" . (>= 2) . length
        let run = runWaiting env queue >>= \ran -> tryReadMVar end >>= \ended ->
              when (ran || isNothing ended) $ threadDelay 1000 >> run
        timeout 60_000_000 run >>= (@?= Just ())
        tests <- traverse readIORef env.testRefs
        [ ((.call) <$> test.reproducer) | test <- tests, nameOfTest test == "some", didFail test ] @?= [[SolCall ("some", [AbiUInt 256 2])]]
        files >>= (@?= [])
        length <$> unsureTests env >>= (@?= 0)
        readTVarIO queue.tripwires >>= (@?= 0)
  , withCores "a failure that hevm had not seen when the program was stopped is in a folder, and runs again" $
      withSystemTempDirectory "waiting" $ \dir -> do
        let campaign = prepare "cores/Foundry.sol" "Selfdestructs" FastEvm $ \conf -> (alone Foundry conf) { corpusDir = Just dir }
        (env0, vm, dict) <- campaign
        (env, stop) <- withThreads env0 vm
        stop -- hevm looks at nothing
        worker <- forkFinally (void $ work env vm dict { defSeed = 1 } [] 1000000) (const $ pure ())
        let wait = unsureTests env >>= \unsure -> when (null unsure) $ threadDelay 5000 >> wait
        timeout 60_000_000 wait >>= (@?= Just ())
        killThread worker
        failures env >>= (@?= [])
        length <$> listDirectory (dir </> waitingFolder) >>= (@?= 1)
        (again, _, _) <- campaign
        corpus <- loadInitialCorpus again
        length corpus @?= 1
        void $ agent again vm dict corpus 1
        failures again >>= (@?= ["many"])
        listDirectory (dir </> waitingFolder) >>= (@?= [])
  ]
  where
  withCores name act = testCase name $ when Evm2.available act
  here = 0x1000000000000000000000000000000000000001 :: Addr
  there = 2
  tx call = Tx { call, src = 1, dst = here, gas = 0, gasprice = 0, value = 0, delay = (0, 0) }

alone :: CoreKind -> CampaignConf -> CampaignConf
alone kind conf = conf { cores = [kind], workers = Just 1, seqLen = 100 }

-- | A campaign of one foundry worker with this seed and so many calls.
fuzzed :: Text -> Int -> Int -> (CampaignConf -> CampaignConf) -> IO (Env, WorkerState)
fuzzed contract seed limit change = do
  (env, vm, dict) <- prepare "cores/Foundry.sol" contract FastEvm $ \conf -> change (alone Foundry conf) { testLimit = limit }
  (env,) <$> agent env vm dict { defSeed = seed } [] limit

-- | Fuzz until this is so. When it happens is chance: the limit is some 40 times
-- the calls that it takes on average, so that no seed is too unlucky.
finds :: (Eq a, Show a) => String -> Text -> Int -> (Env -> IO a) -> a -> IO ()
finds mode contract seed look wanted = do
  (env, vm, dict) <- prepareFor mode "cores/Foundry.sol" contract FastEvm $ \conf -> (alone Foundry conf) { shrinkLimit = 500 }
  end <- newEmptyMVar
  worker <- forkFinally (void $ agent env vm dict { defSeed = seed } [] 1000000) (putMVar end)
  let wait = do
        ended <- tryReadMVar end
        found <- look env
        if found == wanted || isJust ended then pure found else threadDelay 5000 >> wait
  found <- wait
  killThread worker
  void $ takeMVar end
  assertEqual ("seed " <> show seed) wanted found

-- | A worker that only replays these sequences.
replayed :: CoreKind -> Text -> [[Tx]] -> IO (Env, WorkerState)
replayed kind contract corpus = do
  (env, vm, dict) <- prepare "cores/Foundry.sol" contract FastEvm $ alone kind
  -- without a call to make it would only shrink, and have no core
  (env,) <$> agent env vm dict [ ("", pure $ Just txs) | txs <- corpus ] 1

-- | The functions that a foundry worker calls.
namesOf :: Targets -> [Text]
namesOf targets = sort [ name | ((_, signatures), _) <- targets.chosen, (name, _) <- toList signatures ]

agent :: Env -> VM Concrete -> GenDict -> [(FilePath, IO (Maybe [Tx]))] -> Int -> IO WorkerState
agent env0 vm dict corpus limit = do
  (env, stop) <- withThreads env0 vm
  work env vm dict corpus limit `finally` stop

-- | The same without the threads that run hevm beside the worker.
work :: Env -> VM Concrete -> GenDict -> [(FilePath, IO (Maybe [Tx]))] -> Int -> IO WorkerState
work = workAs 0

-- | As the worker with this number.
workAs :: Int -> Env -> VM Concrete -> GenDict -> [(FilePath, IO (Maybe [Tx]))] -> Int -> IO WorkerState
workAs number env vm dict corpus limit = do
  bus <- newBroadcastTChanIO
  stateRef <- newIORef initialWorkerState
  runAgent (FuzzerAgent number number vm dict corpus limit stateRef True) bus env
  readIORef stateRef

-- | How many instructions and jumps were covered.
covered :: Env -> IO (Int, Int)
covered env = (,) <$> readPrimVar env.coveragePoints <*> readPrimVar env.coverageEdgePoints

-- | The failed tests, each with the functions of its calls.
callsOf :: Env -> IO [(Text, [Text])]
callsOf env = do
  tests <- traverse readIORef env.testRefs
  pure $ sort [ (nameOfTest test, [ called | Tx { call = SolCall (called, _) } <- test.reproducer ]) | test <- tests, didFail test ]

nameOfTest :: EchidnaTest -> Text
nameOfTest test = case test.testType of
  AssertionTest _ (function, _) _ -> function
  PropertyTest function _ -> function
  CallTest function _ -> function
  _ -> "another test"

-- | The functions with a failed assertion.
failures :: Env -> IO [Text]
failures env = do
  tests <- traverse readIORef env.testRefs
  pure [ name | test <- tests, didFail test, AssertionTest _ (name, _) _ <- [test.testType] ]
