{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Tests.Cluster (clusterTests) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async qualified as Async
import Control.Concurrent.MVar
import Control.Concurrent.STM
import Control.Monad (forM, forM_, replicateM, unless, void, when)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Random.Strict (MonadRandom, RandT, StdGen, evalRandT, mkStdGen)
import Control.Monad.Reader (MonadIO(..), ReaderT, runReaderT)
import Control.Monad.State.Strict (StateT, evalStateT, gets)
import Data.Aeson (FromJSON, ToJSON, Value(..), eitherDecode, encode, object, (.:), (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy.Char8 qualified as LBSC
import Data.Either (isLeft, lefts, rights)
import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.IORef
import Data.List (isSuffixOf, sort)
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Directory (doesFileExist, listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck (Gen, chooseInt, elements, forAll, listOf, oneof, testProperty, (===))

import EVM.ABI (AbiValue(..))
import EVM.Solidity (CodeType(..))
import EVM.Types (VM(..), VMType(Concrete))

import Common (testConfig)
import Echidna (prepareContract)
import Echidna.ABI (GenDict)
import Echidna.Agent.Fuzzer (FuzzerAgent(..))
import Echidna.Cluster.Background (backgroundStep)
import Echidna.Cluster.BreakKey
import Echidna.Cluster.Breaks (acknowledgeBreak, breakSummary, handlerOf, sendAgain)
import Echidna.Cluster.Client (restoreState, saveState, withClusterAgent, withClusterAgentUsing)
import Echidna.Cluster.History
import Echidna.Cluster.Hooks (isOwnCall, queueCandidate, queueFinding)
import Echidna.Cluster.Hub.Files (openRecords)
import Echidna.Cluster.Hub.Log
import Echidna.Cluster.Hub.Server
import Echidna.Cluster.Hub.State
import Echidna.Cluster.Points (attributePoints, callCoverage, missingPoints)
import Echidna.Cluster.PointsLog (withPointsLog)
import Echidna.Cluster.Pool
import Echidna.Cluster.Protocol
import Echidna.Cluster.Queue
import Echidna.Cluster.Replay
import Echidna.Cluster.Setup (buildReference, checkCluster, hashInitialState)
import Echidna.Cluster.Transport
import Echidna.Cluster.Worker (clusterStep, expectedCost, withinShare)
import Echidna.Config (parseConfig)
import Echidna.Exec (execTx)
import Echidna.Execution (beginningAt, callseqFrom, callseqWith)
import Echidna.Minimize (verifyMinimized)
import Echidna.Solidity (compileContracts)
import Echidna.Types.Agent (runAgent)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState)
import Echidna.Types.Cluster qualified as C
import Echidna.Types.Cluster (BreakHits(..), BreakReport(..), Candidate(..), ClusterConf(..), ClusterEnv(..), Counters(..), Finding(..), HubStatus(..), ImportedSequence(..), MismatchReport(..), SequenceOrigin(..))
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Core (CoreKind(..), FoundryRuns(..))
import Echidna.Types.Corpus (corpusFromList, corpusSize)
import Echidna.Types.Coverage.PointId
import Echidna.Types.SavedState (SavedState(..), StartPool(..))
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Solidity (Filter(..), SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), didFail, getAssertionFunctionName, isAssertionTest)
import Echidna.Types.Tx (Tx(..), TxCall(..), basicTx)

clusterTests :: TestTree
clusterTests = testGroup "Cluster"
  [ protocolTests, queueTests, poolTests, hubTests, logTests, configTests, shardTests, breakTests, networkTests ]

-- * Protocol

genPoint :: Gen CoveragePointId
genPoint = CoveragePointId
  <$> elements [Creation, Runtime]
  <*> (fromIntegral <$> chooseInt (0, 3))
  <*> chooseInt (0, 65535)
  <*> oneof [DepthPoint <$> chooseInt (0, 63), ResultPoint <$> chooseInt (0, 29), pure EdgePoint]

roundTrips :: (Eq a, Show a, ToJSON a, FromJSON a) => a -> Assertion
roundTrips x = eitherDecode (encode x) @?= Right x

protocolTests :: TestTree
protocolTests = testGroup "protocol"
  [ testProperty "points survive the wire" $ forAll (Set.fromList <$> listOf genPoint) $ \ps ->
      eitherDecode (encode (PointSet ps)) === Right (PointSet ps)
  , testCase "the points of a whole suite are encoded in time" $ do
      let ps = pts [1 .. 200000]
      size <- timeout 20000000 (let !n = LBSC.length (encode (PointSet ps)) in pure n)
      assertBool "too slow" (maybe False (> 200000) size)
  , testCase "shard messages survive the wire" $ mapM_ roundTrips
      [ Ready { cursor = 3, credit = 7 }
      , Offer { offer = 1, handler = "deposit(uint256)", points = PointSet (pts [1, 2]) }
      , Sequence { offer = 1, handler = "h", points = PointSet (pts [1]), txs = [call "deposit" 5], certificate = targetResult }
      , Abandon { offer = 1, reason = "not deterministic" }
      , Break { breakId = "id", handler = "h", cause = Just "LIQ-01: ü", outcome = "Panic(1)", logs = ["A(1)", "ü"], foundAt = 1.5, foundHow = Just "foundry worker, replaying coverage/1.txt", txs = [call "liquidate" 0] }
      , Break { breakId = "id", handler = "h", cause = Nothing, outcome = "Panic(1)", logs = [], foundAt = 0, foundHow = Nothing, txs = [] }
      , Hits { totals = [BreakHits "g" 3 1.5] }, MinimizedBreak { breakId = "id", txs = [call "f" 1], certificate = targetResult }
      , Mismatch { report = MismatchReport { number = 1, missing = 2, promised = 3, detail = "d" } }
      ]
  , testCase "hub messages survive the wire" $ mapM_ roundTrips
      [ Welcome { hubId = "hub" }, Rejected { reason = "no" }, Wanted { offer = 1, wanted = 3 }
      , NotWanted { offer = 1, retryAfter = Just 5 }, Accepted { offer = 1 }, BreakAck { breakId = "id", minimize = True }
      , Import { number = 4, origin = "a", handler = "h", points = PointSet (pts [9]), txs = [call "borrow" 1] } ]
  , testCase "only two criteria count as a proof" $ do
      certificateCriterion targetResult @?= Just "TargetResult"
      certificateCriterion (object ["criterion" .= ("StrictState" :: Text)]) @?= Just "StrictState"
      certificateCriterion (object ["criterion" .= ("Whatever" :: Text)]) @?= Nothing
      certificateCriterion (object ["proof" .= ("unproven placeholder" :: Text)]) @?= Nothing
  , testCase "hub addresses" $ do
      parseHubAddress "wss://hub.example:7700" @?= Right (HubAddress True "hub.example" 7700)
      parseHubAddress "ws://[::1]:80/" @?= Right (HubAddress False "::1" 80)
      forM_ ["http://a:1", "wss://a", "wss://:1", "wss://a:0", "wss://a:1/path"] $ \url ->
        assertBool (T.unpack url) $ either (const True) (const False) (parseHubAddress url)
      assertBool "loopback" $ all isLoopback ["127.0.0.1", "localhost", "::1"]
      assertBool "not loopback" $ not $ any isLoopback ["127.evil.example", "10.0.0.1", "0.0.0.0"]
  ]

pts :: [Int] -> Set.Set CoveragePointId
pts = Set.fromList . map (\i -> CoveragePointId Runtime 1 i (DepthPoint 0))

targetResult :: Value
targetResult = object ["criterion" .= ("TargetResult" :: Text)]

call :: Text -> Integer -> Tx
call f x = basicTx f [AbiUInt 256 (fromInteger x)] 0x10000 contractAddress 12500000 (0, 0)
  where contractAddress = testConfig.solConf.contractAddr

-- * Pure parts of the shard

queueTests :: TestTree
queueTests = testGroup "candidate queue"
  [ testCase "best first, oldest first among equals" $ do
      let q = fst (insertAll 10 [(1, 'a'), (5, 'b'), (5, 'c'), (2, 'd')])
      drain q @?= "bcda"
  , testCase "a full queue drops the oldest and counts it" $ do
      let (q, dropped) = insertAll 2 [(1, 'a'), (5, 'b'), (0, 'c'), (3, 'd')]
      drain q @?= "dc"
      dropped @?= 2
      queueSize q @?= 2
  ]
  where
    insertAll limit = foldl (\(q, n) (p, x) -> (+ n) <$> insertBounded limit p x q) (emptyQueue, 0 :: Int)
    drain q = maybe [] (\(x, rest) -> x : drain rest) (popBest q)

poolTests :: TestTree
poolTests = testGroup "import pool"
  [ testCase "an import goes with its last use, whether it paid off or not" $ do
      Just ((ident, entry), pool) <- pure (draw 1 0.5 one)
      (ident, entry.uses, poolCount pool, pool.used, pool.retired) @?= (1, 0, 0, 1, 1)
      isNothing (draw 1 0.5 pool) @?= True
      let twice = [ snd <$> draw 2 0 one, snd <$> draw 2 0 one >>= fmap snd . draw 2 0 ]
      map (fmap (\p -> (poolCount p, p.used, p.retired))) twice @?= [Just (1, 1, 0), Just (0, 2, 1)]
      let paid = recordSuccess pool
      (poolCount paid, paid.paidOff) @?= (0, 1)
  , testCase "all imports are equally likely" $ do
      let pool = foldr (\n -> admit 10 n "h" []) emptyPool [1 .. 3]
          picks = [ fst . fst <$> draw 1 (fromIntegral i / 300) pool | i <- [0 .. 299 :: Int] ]
      [ length (filter (== Just n) picks) | n <- [1 .. 3] ] @?= [100, 100, 100]
  , testProperty "an import with waits stays in one piece" $ \seed (n :: Int) (m :: Int) ->
      let imported = Left <$> [1 .. abs n `mod` 9]; own = Right <$> [1 .. abs m `mod` 99]
          (mixed, after) = runIdentity $ evalRandT (insertInto imported own) (mkStdGen seed)
      in (take (length imported) (drop (after - length imported) mixed), rights mixed)
           === (imported, [1 .. abs m `mod` 99])
  , testProperty "mixing keeps both sequences whole and in order" $ \seed (n :: Int) (m :: Int) ->
      let imported = Left <$> [1 .. abs n `mod` 9]; own = Right <$> [1 .. abs m `mod` 99]
          (mixed, after) = runIdentity $ evalRandT (mixInto imported own) (mkStdGen seed)
      in (lefts mixed, rights mixed, lefts (drop after mixed), null imported || isLeft (mixed !! (after - 1)))
           === ([1 .. abs n `mod` 9], [1 .. abs m `mod` 99], [], True)
  , testCase "mixing reaches every order-preserving way equally often" $ do
      let mixes = runIdentity $ evalRandT (replicateM 6000 (fst <$> mixInto "ab" "xy")) (mkStdGen 1)
          counts = Map.fromListWith (+) [ (x, 1 :: Int) | x <- mixes ]
      Map.keys counts @?= ["abxy", "axby", "axyb", "xaby", "xayb", "xyab"]
      assertBool (show counts) $ all (\c -> c > 850 && c < 1150) counts
  , testCase "a full pool drops the most used import" $ do
      -- the second one is used, the first one is not
      Just (_, pool) <- pure (draw 5 0.9 (admit 2 2 "h" [] one))
      let pool' = admit 2 3 "h" [] pool
      (Map.keys pool'.entries, pool'.evicted) @?= ([1, 3], 1)
  , testCase "shares are caps" $ do
      withinShare 0.1 0 100 10 @?= True
      withinShare 0.1 1 100 10 @?= False
      withinShare 0.1 0 0 1 @?= False
      withinShare 0 0 100000 1 @?= False
  ]
  where one = admit 10 1 "h" [] emptyPool

-- * Hub decisions

hubConf :: HubConf
hubConf = HubConf { reservationTimeout = 100, allowUnproven = False }

build0 :: BuildReference
build0 = BuildReference
  { stateHash = Just (T.replicate 64 "a"), buildHash = "0xb", chainId = Just "0x1", forkBlock = Just 10, echidnaVersion = "1", coverageEdges = True }

helloFrom :: Text -> Hello
helloFrom shard = helloWith shard token0 build0

helloWith :: Text -> Text -> BuildReference -> Hello
helloWith shard token build = Hello
  { protocol = protocolVersion, token, shard, runId = "run of " <> shard, build, proven = True }

-- | Feed inputs at the given times; returns the last effects.
run :: HubState -> [(Double, Input)] -> (HubState, [Effect])
run st = foldl (\(s, _) (now, input) -> step hubConf now input s) (st, [])

-- | Shards a and b joined on connections 1 and 2, ready for imports.
twoShards :: HubState
twoShards = fst $ run (emptyHub "hub")
  [ (0, Joined 1 (helloFrom "a")), (0, Received 1 (Ready 0 10))
  , (0, Joined 2 (helloFrom "b")), (0, Received 2 (Ready 0 10)) ]

offerOf, sequenceOf :: Int -> [Int] -> ShardMessage
offerOf ident ps = Offer { offer = ident, handler = "h", points = PointSet (pts ps) }
sequenceOf ident ps = Sequence
  { offer = ident, handler = "h", points = PointSet (pts ps), txs = [call "deposit" 1], certificate = targetResult }

imports :: Int -> [Effect] -> [Int]
imports conn effects = [ n | Send c Import { number = n } <- effects, c == conn ]

hubTests :: TestTree
hubTests = testGroup "hub"
  [ testCase "a delivered sequence goes to the other shards only" $ do
      let (st1, offered) = run twoShards [(1, Received 1 (offerOf 7 [1, 2]))]
          (st2, effects) = run st1 [(2, Received 1 (sequenceOf 7 [1, 2]))]
      offered @?= [Send 1 (Wanted 7 2)]
      assertBool "accepted" $ Send 1 (Accepted 7) `elem` effects
      (imports 1 effects, imports 2 effects) @?= ([], [1])
      st2.known @?= pts [1, 2]
      snd (run st2 [(3, Received 2 (offerOf 8 [1, 2]))]) @?= [Send 2 (NotWanted 8 Nothing)]
  , testCase "reserved points are refused with a time to retry, then free again" $ do
      let (st, _) = run twoShards [(1, Received 1 (offerOf 7 [1]))]
      snd (run st [(11, Received 2 (offerOf 8 [1]))]) @?= [Send 2 (NotWanted 8 (Just 90))]
      snd (run st [(101, Received 2 (offerOf 8 [1]))]) @?= [Send 2 (Wanted 8 1)]
  , testCase "an abandoned reservation is free at once" $
      snd (run twoShards [ (1, Received 1 (offerOf 7 [1])), (2, Received 1 (Abandon 7 "failed"))
                         , (3, Received 2 (offerOf 8 [1])) ]) @?= [Send 2 (Wanted 8 1)]
  , testCase "an offer with one free point is wanted" $
      snd (run twoShards [(1, Received 1 (offerOf 7 [1])), (2, Received 2 (offerOf 8 [1, 2]))])
        @?= [Send 2 (Wanted 8 1)]
  , testCase "after a timeout the first delivery wins" $ do
      let (st, effects) = run twoShards
            [ (1, Received 1 (offerOf 7 [1])), (200, Received 2 (offerOf 8 [1]))
            , (201, Received 1 (sequenceOf 7 [1])), (202, Received 2 (sequenceOf 8 [1])) ]
      effects @?= [Send 2 (NotWanted 8 Nothing)]
      Map.size st.sequences @?= 1
  , testCase "declined offers are counted by shard and reason" $ do
      let (st, _) = run twoShards
            [ (1, Received 1 (offerOf 7 [1])), (2, Received 2 (offerOf 8 [1])), (3, Received 1 (sequenceOf 7 [1]))
            , (4, Received 2 (offerOf 9 [1])), (5, Received 2 (offerOf 10 [1])), (6, Received 2 (sequenceOf 11 [1])) ]
      st.declined @?= Map.fromList
        [("b", Map.fromList [("reserved by another shard", 1), ("known points", 2), ("nothing new in the sequence", 1)])]
  , testCase "a sequence without a proof is refused" $ do
      let noProof = Sequence
            { offer = 7, handler = "h", points = PointSet (pts [1]), txs = [call "deposit" 1]
            , certificate = object ["proof" .= ("unproven placeholder" :: Text)] }
          (st, effects) = run twoShards [(1, Received 1 noProof)]
      (effects, Map.size st.sequences) @?= ([Send 1 (NotWanted 7 Nothing)], 0)
  , testCase "a slow shard gets only what it has room for, and loses nothing" $ do
      let deliver i = (1, Received 1 (sequenceOf i [i]))
          (st1, _) = run twoShards [(1, Received 2 (Ready 0 2))]
          (st2, _) = run st1 (map deliver [1 .. 5])
          (st3, more) = run st2 [(2, Received 2 (Ready 2 2))]
      fmap (.cursor) (Map.lookup 2 st2.sessions) @?= Just 2
      imports 2 more @?= [3, 4]
      imports 2 (snd (run st3 [(3, Received 2 (Ready 4 2))])) @?= [5]
  , testCase "a reconnecting shard goes on from its cursor" $ do
      let (st, _) = run twoShards
            [ (1, Received 1 (sequenceOf 1 [1])), (2, Left' 2), (3, Received 1 (sequenceOf 2 [2]))
            , (4, Joined 3 (helloFrom "b")) ]
      imports 3 (snd (run st [(5, Received 3 (Ready 1 10))])) @?= [2]
  , testCase "the same process may reconnect over a dead connection, another one may not" $ do
      let again = snd $ run twoShards [(1, Joined 3 (helloFrom "a"))]
          other = snd $ run twoShards [(1, Joined 3 (helloFrom "a") { runId = "another process" })]
      again @?= [Close 1, Send 3 (Welcome "hub")]
      refusal other @?= Just "a shard named a is connected already"
  , testCase "a shard with another build is refused" $ do
      let refused change = refusal $ snd $ run twoShards [(1, Joined 3 (helloWith "c" token0 (change build0)))]
      refused id @?= Nothing
      refused (\b -> b { forkBlock = Just 11 }) @?= Just "fork block differs: the cluster has Just 10, this shard Just 11"
      refused (\b -> b { chainId = Just "0x2" } :: BuildReference) @?= Just "chain differs: the cluster has 0x1, this shard 0x2"
      refused (\b -> b { chainId = Nothing } :: BuildReference) @?= Just "chain differs: the cluster has 0x1, this shard none"
      assertBool "state" $ isJust $ refused (\b -> b { stateHash = Just (T.replicate 64 "b") })
      assertBool "build" $ isJust $ refused (\b -> b { buildHash = "0xc" })
      assertBool "version" $ isJust $ refused (\b -> b { echidnaVersion = "2" })
      assertBool "edges" $ isJust $ refused (\b -> BuildReference b.stateHash b.buildHash b.chainId b.forkBlock b.echidnaVersion False)
  , testCase "a shard without a valid state hash is never matched, not even the first" $ do
      forM_ [Nothing, Just "", Just "0x0"] $ \stateHash -> do
        let hello = helloWith "c" token0 build0 { stateHash }
            (st, effects) = run (emptyHub "hub") [(1, Joined 1 hello)]
        assertBool (show stateHash) $ isJust (refusal effects)
        (st.reference, Map.size st.sessions) @?= (Nothing, 0)
  , testCase "an unproven build is refused" $
      assertBool "refused" $ isJust $ refusal $ snd $
        run (emptyHub "hub") [(1, Joined 1 (helloFrom "a") { proven = False })]
  , testCase "breaks are grouped by handler and reason without its numbers" $ do
      let st = breaksOf [ ("1", Just "Expected 5 == 7"), ("2", Just "Expected 123 == 0xff"), ("3", Just "Expected 5 != 7") ]
      Set.fromList [ (g.reports, g.firstBreak) | g <- Map.elems st.breaks ] @?= Set.fromList [(1, "3"), (2, "1")]
      number "break_groups" st @?= Just 2
  , testCase "breaks without a reason are all kept apart, and not part of the total" $ do
      let st = breaksOf [("1", Nothing), ("2", Nothing), ("3", Just " ")]
      length st.breaks @?= 3
      number "break_groups" st @?= Just 0
      assertBool "shown" $ "reason unknown" `T.isInfixOf` T.pack (show (hubStatus 0 st))
  , testCase "a break sent twice is acknowledged twice and counted once" $ do
      let message = breakOf 5 "1" (Just "r") [call "f" 1]
          (st, effects) = run twoShards [(1, Received 1 message), (2, Received 1 message)]
      effects @?= [Send 1 (BreakAck "1" True)]
      sum ((.reports) <$> st.breaks) @?= 1
  , testCase "the same break on two shards is one group, with one minimized sequence" $ do
      let long = replicate 5 (call "f" 1)
          minimized certificate = MinimizedBreak { breakId = "1", txs = [call "f" 1], certificate }
          (st, effects) = run twoShards
            [ (1, Received 1 (breakOf 5 "1" (Just "a is 5") long)), (2, Received 2 (breakOf 9 "2" (Just "a is 6") (drop 1 long))) ]
          (st', _) = run st [(3, Received 1 (minimized targetResult))]
      -- only the first one is asked to minimize it
      [ e | e@Send {} <- effects ] @?= [Send 2 (BreakAck "2" False)]
      [ (g.reports, sum g.hits, Set.toList g.foundBy, g.firstBreak, g.firstAt, g.lastAt, g.shortest, g.minimized) | g <- Map.elems st'.breaks ]
        @?= [(2, 2, ["a", "b"], "1", 5, 9, (4, "2"), Just (1, "1"))]
      -- one is enough, and it needs a proof
      snd (run st' [(4, Received 1 (minimized targetResult))]) @?= []
      snd (run st [(3, Received 1 (minimized Null))]) @?= []
  , testCase "hits are totals: repeating them, a reconnect and a restart change nothing" $ do
      let hits n = Hits [BreakHits { group = groupId (breakKey "h" (Just "r") ""), hits = n, lastAt = 20 }]
          total st = sum [ sum g.hits | g <- Map.elems st.breaks ]
          (st1, _) = run twoShards [(1, Received 1 (breakOf 5 "1" (Just "r") [])), (2, Received 1 (hits 7))]
          (st2, again) = run st1 [(3, Received 1 (hits 7))]
          (st3, _) = run st2 [(4, Left' 1), (5, Joined 3 (helloFrom "a")), (6, Received 3 (hits 9))]
          -- another process of the same shard starts from zero
          (st4, _) = run st3 [(7, Left' 3), (8, Joined 4 (helloFrom "a") { runId = "later" }), (9, Received 4 (hits 2))]
      map total [st1, st2, st3, st4] @?= [7, 7, 9, 11]
      again @?= []
      [ g.lastAt | g <- Map.elems st4.breaks ] @?= [20]
  , testCase "numbers in names and property ids stay" $ do
      withoutNumbers "token0: -12 > 0xAb3 (x1_2), 7e" @?= "token0: # > # (x1_2), #e"
      withoutNumbers "LIQ-01: debt 5 left" @?= "LIQ-01: debt # left"
      length (breaksOf [("1", Just "LIQ-01: debt 5"), ("2", Just "LIQ-02: debt 5"), ("3", Just "LIQ-01: debt 6")]).breaks @?= 2
  , testCase "import mismatches show up in the status" $ do
      let (st, _) = run twoShards [(1, Received 2 (Mismatch (MismatchReport 1 2 3 "d")))]
      fmap (.mismatches) (Map.lookup "b" st.shards) @?= Just 1
      assertBool "shown" $ "(\"import_mismatches\",Number 1.0)" `T.isInfixOf` T.pack (show (hubStatus 0 st))
  ]
  where
    refusal effects = case [ r | Send _ (Rejected r) <- effects ] of { r:_ -> Just r; [] -> Nothing }
    breaksOf bs = fst $ run twoShards [ (1, Received 1 (breakOf 0 breakId cause [])) | (breakId, cause) <- bs ]

breakOf :: Double -> Text -> Maybe Text -> [Tx] -> ShardMessage
breakOf foundAt breakId cause txs = Break { breakId, handler = "h", cause, outcome = "Panic(1)", logs = ["Note()"], foundAt, foundHow = Nothing, txs }

field :: FromJSON a => Text -> Value -> Maybe a
field name = \case
  Object o -> parseMaybe (.: Key.fromText name) o
  _ -> Nothing

-- | A number in the status.
number :: Text -> HubState -> Maybe Int
number name = field name . hubStatus 0

logTests :: TestTree
logTests = testGroup "hub log"
  [ testCase "a restarted hub has the same state" $ withSystemTempDirectory "hub" $ \dir -> do
      let path = dir </> "hub.log"
          (records, st) = history
      openOk path >>= \(l, old) -> (old @?= []) >> appendLog l records >> closeLog l
      (l, restored) <- openOk path
      closeLog l
      restored @?= records
      foldl (flip applyRecord) (emptyHub "") restored @?= st { sessions = mempty, reservations = mempty, contacts = mempty }
  , testCase "a cut-off last line is dropped, and the log goes on" $ withSystemTempDirectory "hub" $ \dir -> do
      let path = dir </> "hub.log"
          (records, _) = history
      openOk path >>= \(l, _) -> appendLog l records >> closeLog l
      whole <- BSC.readFile path
      BSC.writeFile path (BSC.take (BSC.length whole - 10) whole)
      (l, kept) <- openOk path
      kept @?= init records
      appendLog l [last records]
      closeLog l
      BSC.readFile path >>= (@?= whole)
  , testCase "damage in the middle is an error" $ withSystemTempDirectory "hub" $ \dir -> do
      let path = dir </> "hub.log"
      BSC.writeFile path "{\"broken\n{\"type\":\"LogHub\",\"ident\":\"x\"}\n"
      openLog path >>= either (const $ pure ()) (const $ assertFailure "opened a damaged log")
  ]
  where
    openOk path = openLog path >>= either assertFailure pure
    history =
      let inputs = [ (0, Joined 1 (helloFrom "a")), (1, Received 1 (sequenceOf 1 [1, 2]))
                   , (2, Received 1 (breakOf 1 "1" (Just "r") [call "f" 1, call "f" 2]))
                   , (2, Received 1 (Hits [BreakHits (groupId (breakKey "h" (Just "r") "")) 12 3]))
                   , (2, Received 1 MinimizedBreak { breakId = "1", txs = [call "f" 2], certificate = targetResult })
                   , (3, Received 1 (sequenceOf 2 [2, 3])), (4, Received 1 (Mismatch (MismatchReport 1 1 1 ""))) ]
          go (s, rs) (now, i) = let (s', es) = step hubConf now i s in (s', rs <> [ r | Persist r <- es ])
          (st, records) = foldl go (emptyHub "hub", []) inputs
      in (LogHub "hub" : records, st)

-- * Configuration

configTests :: TestTree
configTests = testGroup "configuration"
  [ testCase "off without a cluster section" $ do
      assertBool "off" $ not (isJust testConfig.clusterConf)
      (env, _, _) <- prepare testConfig { solConf = (testConfig.solConf) { testMode = "assertion", disableSlither = True } }
      assertBool "no state" $ not (isJust env.cluster)
  , testCase "unknown keys and a token in the file are refused" $ do
      decodes [] @?= True
      decodes ["token" .= ("secret" :: Text)] @?= False
      decodes ["wamrup" .= (1 :: Int)] @?= False
      decodes ["importShare" .= (1.5 :: Double)] @?= False
  , testCase "a build that proves needs no allowUnproven" $ do
      cfg <- shardConfig "a" 1
      withToken $ \tokenFile -> do
        let verdict change = either (const False) (const True) <$> checkCluster cfg (change (base cfg) { tokenFile = Just tokenFile })
        verdict id >>= (@?= True)
        verdict (\c -> c { allowUnproven = False }) >>= (@?= True)
        verdict (\c -> c { hub = "ws://10.0.0.1:7700" }) >>= (@?= False)
        verdict (\c -> c { hub = "ws://10.0.0.1:7700", allowInsecure = True }) >>= (@?= True)
        verdict (\c -> c { hub = "wss://10.0.0.1:7700" }) >>= (@?= True)
        -- a fork without a fixed block differs from host to host
        let forked rpcBlock = either (const False) (const True) <$>
              checkCluster cfg { rpcUrl = Just "http://127.0.0.1:1", rpcBlock } (base cfg) { tokenFile = Just tokenFile }
        forked Nothing >>= (@?= False)
        forked (Just 1) >>= (@?= True)
  ]
  where
    decodes extra = case eitherDecode @ClusterConf (encode (object (["hub" .= ("ws://127.0.0.1:1" :: Text), "shard" .= ("a" :: Text)] <> extra))) of
      Right _ -> True
      Left _ -> False
    base cfg = maybe (error "no cluster") id cfg.clusterConf

-- * One shard, without a hub

token0 :: Text
token0 = "a token for the tests"

withToken :: (FilePath -> IO a) -> IO a
withToken action = withSystemTempDirectory "token" $ \dir -> do
  writeFile (dir </> "token") (T.unpack token0 <> "\n")
  action (dir </> "token")

shardConfig :: FilePath -> Int -> IO EConfig
shardConfig name port = do
  parsed <- parseConfig ("cluster/shard-" <> name <> ".yaml")
  let cfg = parsed.econfig
  pure cfg
    { solConf = cfg.solConf { quiet = True, disableSlither = True }
    , campaignConf = cfg.campaignConf { seed = Just 1, workers = Just 1 }
    , clusterConf = (\c -> c { hub = "ws://127.0.0.1:" <> T.pack (show port), warmup = 0 }) <$> cfg.clusterConf }

prepare :: EConfig -> IO (Env, VM Concrete, GenDict)
prepare = prepareFile "cluster/lending.sol"

prepareFile :: FilePath -> EConfig -> IO (Env, VM Concrete, GenDict)
prepareFile path cfg = do
  let file = path :| []
  buildOutput <- compileContracts cfg.solConf file
  (vm, env, dict) <- prepareContract cfg file buildOutput Nothing 1
  pure (env, vm, dict)

-- | Two modules of Echidna define the MonadThrow instance of RandT, and both
-- are visible here, so this one has its own.
newtype Random a = Random (RandT StdGen IO a)
  deriving newtype (Functor, Applicative, Monad, MonadIO, MonadRandom)

instance MonadThrow Random where
  throwM = Random . liftIO . throwM

type Worker = StateT WorkerState (ReaderT Env Random)

worker :: (Env, VM Concrete, GenDict) -> Worker a -> IO a
worker (env, _, dict) action =
  evalRandT unwrapped (mkStdGen 1)
  where Random unwrapped = runReaderT (evalStateT action initialWorkerState { genDict = dict }) env

clusterOf :: Env -> ClusterEnv
clusterOf env = maybe (error "no cluster") id env.cluster

-- | Make the next step replay this import.
queueImport :: ClusterEnv -> ImportedSequence -> IO ()
queueImport cluster s = atomically $ do
  modifyTVar' cluster.imports (<> pure s)
  -- enough of a budget
  raiseBudget cluster

-- | Let the background thread do all it has to do, whatever its share.
prepareOffers :: Env -> IO ()
prepareOffers env = do
  before <- (.minimizerCalls) <$> readTVarIO cluster.counters
  atomically $ modifyTVar' cluster.counters $ \c -> c { checkCalls = c.checkCalls + 1000000 }
  let go = backgroundStep env cluster >>= \more -> when more go
  go
  atomically $ modifyTVar' cluster.counters $ \c ->
    c { checkCalls = c.checkCalls - 1000000, minimizerCalls = before }
  where cluster = clusterOf env

raiseBudget :: ClusterEnv -> STM ()
raiseBudget cluster = modifyTVar' cluster.counters $ \c -> c { minimizerCalls = 100000 }

-- | A position that priceDrop and liquidate turn into bad debt.
opened, broken :: [Tx]
opened = [call "deposit" 99, call "borrow" 74998]
broken = opened <> [drop20, drop20, call "liquidate" 0]
  where drop20 = basicTx "priceDrop" [AbiUInt 8 20] 0x10000 testConfig.solConf.contractAddr 12500000 (0, 0)

shardTests :: TestTree
shardTests = testGroup "shard"
  [ testCase "own handlers get credit, foreign ones do not" $ do
      s@(env, vm, _) <- shardConfig "b" 1 >>= prepare
      let cluster = clusterOf env
          kept = corpusSize <$> readIORef env.corpusRef
      worker s $ void $ callseqFrom Generated (pure ()) vm [call "deposit" 1, call "deposit" 2]
      kept >>= (@?= 0)
      c1 <- readTVarIO cluster.counters
      (c1.sequenceCalls, c1.foreignCalls, c1.foreignOnlySequences) @?= (2, 2, 1)
      -- still offered, cut after the call that found it
      prepareOffers env
      Just (candidate, _) <- popBest <$> readTVarIO cluster.candidates
      (candidate.handler, candidate.target, length candidate.txs) @?= ("deposit(uint256)", 0, 1)
      worker s $ void $ callseqFrom Generated (pure ()) vm [call "deposit" 1, call "addNoiseB" 5, call "deposit" 1]
      kept >>= (@?= 1)
      c2 <- readTVarIO cluster.counters
      (c2.sequenceCalls, c2.foreignCalls, c2.foreignOnlySequences) @?= (5, 4, 1)
      C.foreignShare c2 @?= 0.8
  , testCase "the startup corpus stays" $ do
      s@(env, vm, _) <- shardConfig "b" 1 >>= prepare
      worker s $ void $ callseqFrom StartupCorpus (pure ()) vm [call "deposit" 1]
      readIORef env.corpusRef >>= (@?= 1) . corpusSize
  , testCase "an import is checked, pooled, and neither kept nor offered" $ do
      -- shard a finds it, shard b replays it
      finder@(envA, vmA, _) <- shardConfig "a" 1 >>= prepare
      worker finder $ void $ callseqFrom Generated (pure ()) vmA opened
      prepareOffers envA
      promised <- candidatePoints (clusterOf envA) "borrow(uint256)"
      assertBool "found something" $ Set.size promised > 10
      s@(env, vm, _) <- shardConfig "b" 1 >>= prepare
      let cluster = clusterOf env
          import' n points = ImportedSequence { number = n, origin = "a", handler = "borrow(uint256)", points, txs = opened }
          stepOnce = worker s $ clusterStep cluster (pure ()) vm (error "must not generate")
      queueImport cluster (import' 1 promised) >> stepOnce
      -- everything is covered now, which must not make the check blind or strict
      queueImport cluster (import' 2 promised) >> stepOnce
      pool <- readTVarIO cluster.pool
      Map.keys pool.entries @?= [1, 2]
      readIORef env.corpusRef >>= (@?= 0) . corpusSize
      length <$> readTVarIO cluster.findings >>= (@?= 0)
      c <- readTVarIO cluster.counters
      (c.importsReplayed, c.importMismatches, c.importCalls, c.checkCalls, c.foreignCalls) @?= (2, 0, 6, 2, 4)
      -- promise a point of another function: covered before, but not by this call
      worker s $ void $ callseqFrom Generated (pure ()) vm [call "addNoiseB" 5]
      prepareOffers env
      other <- candidatePoints cluster "addNoiseB(uint256)"
      queueImport cluster (import' 3 (promised <> other)) >> stepOnce
      c' <- readTVarIO cluster.counters
      c'.importMismatches @?= 1
      Map.keys . (.entries) <$> readTVarIO cluster.pool >>= (@?= [1, 2])
      reports <- readTVarIO cluster.pendingMismatches
      length reports @?= 1
  , testCase "workers of deep kinds begin where an import ended" $ do
      finder@(envA, vmA, _) <- shardConfig "a" 1 >>= prepare
      worker finder $ void $ callseqFrom Generated (pure ()) vmA opened
      prepareOffers envA
      points <- candidatePoints (clusterOf envA) "borrow(uint256)"
      cfg <- shardConfig "b" 1
      s@(env, vm, _) <- prepare cfg { campaignConf = cfg.campaignConf { cores = [EchidnaDeep, MedusishDeep, Foundry] } }
      let cluster = clusterOf env
          states = maybe (pure []) (fmap (toList . (.states)) . readIORef) env.starts
          replay import' = do
            queueImport cluster import'
            worker s $ clusterStep cluster (pure ()) vm (error "must not generate")
      -- one that does not do what it promised leaves nothing
      replay ImportedSequence { number = 1, origin = "a", handler = "borrow(uint256)", points = Set.map (\p -> p { unitKey = 0 }) points, txs = opened }
      map (.calls) <$> states >>= (@?= [])
      replay ImportedSequence { number = 2, origin = "a", handler = "borrow(uint256)", points, txs = opened }
      left <- states
      map (.calls) left @?= [reverse opened]
      -- what is found from there goes to the hub with all calls after setUp
      worker s $ void $ callseqWith (Just $ beginningAt $ listToMaybe left) Generated (pure ()) vm $ pure . Just <$> drop (length opened) broken
      map (.txs) . toList <$> readTVarIO cluster.findings >>= (@?= [broken])
  , testCase "a break in a handler of another shard is reported with its reason" $ do
      s@(env, vm, _) <- shardConfig "a" 1 >>= prepare
      let cluster = clusterOf env
      queueImport cluster ImportedSequence { number = 1, origin = "b", handler = "liquidate(uint256)", points = mempty, txs = broken }
      worker s $ clusterStep cluster (pure ()) vm (error "must not generate")
      breaks <- Map.elems <$> readTVarIO cluster.collector.pending
      [ (b.handler, b.reason, b.txs) | b <- breaks ]
        @?= [("liquidate(uint256)", Just "LIQ-01: liquidation leaves bad debt", broken)]
      -- the hub asks for a shorter one, which goes next to it
      atomically $ do
        acknowledgeBreak cluster.collector (breakIdOf breaks) True
        raiseBudget cluster
        modifyTVar' cluster.counters $ \c -> c { checkCalls = 10000000 }
      backgroundStep env cluster >>= assertBool "minimized"
      minimized <- readTVarIO cluster.collector.pendingMinimized
      Map.keys minimized @?= [breakIdOf breaks]
      Map.size <$> readTVarIO cluster.collector.pending >>= (@?= 0)
      tests <- traverse readIORef env.testRefs
      [ getAssertionFunctionName t | t <- tests, didFail t, isAssertionTest t ] @?= ["liquidate"]
  , testCase "a generated sequence takes an import, and takes it away from the others" $ do
      cfg <- shardConfig "b" 1
      s@(env, vm, _) <- prepare cfg { clusterConf = (\c -> c { poolProbability = 1 }) <$> cfg.clusterConf }
      let cluster = clusterOf env
          generated = replicate 100 (call "addNoiseB" 0)
          counts = (\p -> (poolCount p, p.used, p.retired)) <$> readTVarIO cluster.pool
      atomically $ forM_ [1, 2] $ \n -> modifyTVar' cluster.pool (admit 10 n "h" [call "deposit" 1])
      forM_ [(1, 1, 1), (0, 2, 2), (0, 2, 2)] $ \expected -> do
        worker s $ do
          before <- gets (.ncalls)
          clusterStep cluster (pure ()) vm (void $ callseqFrom Generated (pure ()) vm generated)
          after <- gets (.ncalls)
          -- 100 calls and the final check, with an import and without
          when (after - before /= 101) $ error (show (before, after))
        counts >>= (@?= expected)
  , testCase "an import is mixed whole into a sequence of the corpus" $ do
      cfg <- shardConfig "b" 1
      let cfg' = cfg { clusterConf = (\c -> c { poolProbability = 1, mixProbability = 1 }) <$> cfg.clusterConf }
      s@(env, vm, _) <- prepare cfg'
      let cluster = clusterOf env
          own = [ call "addNoiseB" (7000 + i) | i <- [1 .. 20] ]
          imported = [call "deposit" 7101, call "deposit" 7102]
      writeIORef env.corpusRef (corpusFromList [(1, own)])
      atomically $ modifyTVar' cluster.pool (admit 10 1 "h" imported)
      worker s $ clusterStep cluster (pure ()) vm (error "must not generate")
      -- the first run finds something, which shows what was executed
      found <- toList <$> readTVarIO cluster.findings
      case found of
        [f] | Just (1, after) <- f.foreignPrefix -> do
          let start = take after f.txs
          filter (`elem` imported) start @?= imported
          drop (after - 1) start @?= drop 1 imported
          let ownCalls = filter (`notElem` imported) start
          assertBool "own calls come first and in between" $ not (null ownCalls)
          ownCalls @?= take (length ownCalls) own
        _ -> assertFailure "expected one find with the import in it"
  , testCase "a slow shard shares early, and new finds do not wait for the minimizer" $ do
      s@(env, vm, _) <- shardConfig "a" 1 >>= prepare
      let cluster = clusterOf env
          candidate = Candidate { txs = opened, target = 1, points = pts [1], handler = "borrow(uint256)", foundAfter = 0 }
          left = (,) <$> (length <$> readTVarIO cluster.findings) <*> (length . queueItems <$> readTVarIO cluster.wanted)
          steps = mapM_ $ \expected -> do
            backgroundStep env cluster >>= (@?= True)
            left >>= (@?= expected)
      worker s $ forM_ [call "deposit" 1, call "borrow" 1] $ \tx -> callseqFrom Generated (pure ()) vm [tx]
      finds <- readTVarIO cluster.findings
      assertBool "the states are there" $ not (any (null . (.before)) finds)
      let want n = forM_ [1 .. n] $ \i -> modifyTVar' cluster.wanted (fst . insertBounded maxBound 1 (i, candidate))
      atomically $ do
        want 2
        -- far too few calls for the whole budget of one minimization
        modifyTVar' cluster.counters $ \c -> c { sequenceCalls = 1000 }
      left >>= (@?= (2, 2))
      -- finds with states take a call each and go first, the newest before the others
      steps [(1, 2)]
      waiting <- toList <$> readTVarIO cluster.findings
      [ f.txs | f <- waiting ] @?= [[call "deposit" 1]]
      steps [(0, 2), (0, 1), (0, 0)]
      -- those that have to be replayed take turns with the minimizations
      atomically $ do
        want 2
        writeTVar cluster.findings ((\f -> f { before = [] } :: Finding) <$> finds)
        writeTVar cluster.attributeNext False
      steps [(2, 1), (1, 1), (1, 0), (0, 0)]
  , testCase "only the newest finds keep their states" $ do
      s@(env, vm, _) <- shardConfig "a" 1 >>= prepare
      let cluster = clusterOf env
      worker s $ void $ callseqFrom Generated (pure ()) vm [call "deposit" 1]
      find : _ <- toList <$> readTVarIO cluster.findings
      atomically $ do
        writeTVar cluster.findings mempty
        forM_ [1 .. 100 :: Int] $ \n -> queueFinding cluster (find { foundAt = fromIntegral n } :: Finding)
      finds <- toList <$> readTVarIO cluster.findings
      [ f.foundAt | f <- finds ] @?= map fromIntegral [1 .. 100 :: Int]
      [ f.foundAt | f <- finds, not (null f.before) ] @?= map fromIntegral [69 .. 100 :: Int]
  , testCase "finds from after the warmup are offered before the easy ones" $ do
      (env, _, _) <- shardConfig "a" 1 >>= prepare
      let cluster = clusterOf env
          found n after = Candidate { txs = opened, target = 1, points = pts [1 .. n], handler = "h", foundAfter = after }
      atomically $ mapM_ (queueCandidate cluster) [found 5000 3, found 1 900, found 9000 4, found 2 1200]
      queue <- drainCandidates <$> readTVarIO cluster.candidates
      [ c.foundAfter | c <- queue ] @?= [1200, 900, 4, 3]
  , testCase "a minimization is expected to take what the others took" $ do
      expectedCost 2000 (0, 0) 100 @?= 400
      expectedCost 2000 (10, 1440) 100 @?= 144
      expectedCost 2000 (10, 100) 60 @?= 60
      expectedCost 200 (1, 5000) 10 @?= 200
  , testCase "imports and minimizations stay within their share of the calls" $ do
      cfg <- shardConfig "b" 1
      s@(env, vm, _) <- prepare cfg { clusterConf = (\c -> c { minimizerBudget = 200 }) <$> cfg.clusterConf }
      let cluster = clusterOf env
          generate = pure (replicate 100 (call "addNoiseB" 0))
          stepOnce = clusterStep cluster (pure ()) vm (generate >>= void . callseqFrom Generated (pure ()) vm)
      reached <- last <$> coverages env vm opened
      let candidate = Candidate { txs = opened, target = 1, points = reached, handler = "borrow(uint256)", foundAfter = 0 }
      atomically $ do
        forM_ [1 .. 1000] $ \n -> modifyTVar' cluster.imports
          (<> pure ImportedSequence { number = n, origin = "a", handler = "h", points = mempty, txs = opened })
        forM_ [1 .. 3] $ \n -> modifyTVar' cluster.wanted (fst . insertBounded maxBound 1 (n, candidate))
      shares <- newIORef []
      worker s $ forM_ [1 .. 160 :: Int] $ const $ do
        stepOnce
        c <- liftIO (readTVarIO cluster.counters)
        liftIO $ do
          void $ backgroundStep env cluster
          c' <- readTVarIO cluster.counters
          -- a minimization may start only while the share has room for what one
          -- takes on average, an attribution when its calls fit
          let needed = if c'.minimized > c.minimized then c.minimizerCalls + 1 else c'.minimizerCalls
          when (c'.minimized > c.minimized || c'.minimizerCalls > c.minimizerCalls) $
            assertBool "minimizer" $ fromIntegral needed <= (cluster.conf.minimizerShare * fromIntegral (C.totalCalls c) :: Double)
        liftIO $ modifyIORef' shares ((c.importCalls, C.totalCalls c) :)
      seen <- readIORef shares
      assertBool "imports" $ and [ fromIntegral i <= 0.1 * (fromIntegral total :: Double) | (i, total) <- seen ]
      c <- readTVarIO cluster.counters
      assertBool "some were replayed" $ c.importsReplayed > 10
      c.minimized @?= 3
      Map.size <$> readTVarIO cluster.pendingSequences >>= (@?= 3)
      Set.size <$> readTVarIO cluster.minimizing >>= (@?= 0)
  , testCase "what goes to the hub is short and proven" $ do
      (env, vm, _) <- shardConfig "a" 1 >>= prepare
      let cluster = clusterOf env
          noisy = [call "addNoiseA" 0, call "deposit" 99, call "resetNoiseA" 0, call "addNoiseA" 1, call "borrow" 74998]
      reached <- last <$> coverages env vm noisy
      let candidate = Candidate { txs = noisy, target = 4, points = reached <> pts [1], handler = "borrow(uint256)", foundAfter = 0 }
      atomically $ do
        modifyTVar' cluster.wanted (fst . insertBounded maxBound 1 (7, candidate))
        modifyTVar' cluster.counters $ \c -> c { checkCalls = 1000000 }
      backgroundStep env cluster >>= (@?= True)
      [(7, sent)] <- Map.toList <$> readTVarIO cluster.pendingSequences
      sent.txs @?= opened
      assertBool "without the point that hevm does not see" $ sent.points == reached
      certificateCriterion sent.certificate @?= Just "TargetResult"
      runReaderT (verifyMinimized vm noisy 4 sent.txs) env >>= either (assertFailure . T.unpack) (const $ pure ())
      used <- (.minimizerCalls) <$> readTVarIO cluster.counters
      assertBool "counts its calls" $ used > 10 && used <= cluster.conf.minimizerBudget
      -- nothing is sent that hevm does not see
      atomically $ modifyTVar' cluster.wanted (fst . insertBounded maxBound 1 (8, (candidate :: Candidate) { points = pts [1] }))
      backgroundStep env cluster >>= (@?= True)
      Map.keys <$> readTVarIO cluster.pendingSequences >>= (@?= [7])
      Map.keys <$> readTVarIO cluster.pendingAbandons >>= (@?= [8])
  , testCase "each call gets the points it is the first to reach" $ do
      s@(env, vm, _) <- shardConfig "a" 1 >>= prepare
      let cluster = clusterOf env
          sequence' = [call "deposit" 99, call "deposit" 98, wait, call "borrow" 74998, call "borrow" 5]
      worker s $ void $ callseqFrom Generated (pure ()) vm sequence'
      [finding] <- toList <$> readTVarIO cluster.findings
      missing <- Set.fromList <$> missingPoints env cluster.knownPoints
      groups <- attributePoints env cluster.knownPoints vm finding { before = [] }
      -- no point twice, and none left over
      Set.fromList (concatMap snd groups) @?= missing
      sum (length . snd <$> groups) @?= Set.size missing
      -- each call reaches what it gets, and none before it does
      reached <- coverages env vm sequence'
      forM_ groups $ \(ix, points) -> do
        assertBool "reached" $ all (`Set.member` (reached !! ix)) points
        assertBool "first" $ not $ any (`Set.member` Set.unions (take ix reached)) points
      missingPoints env cluster.knownPoints >>= (@?= [])
      -- the same with the states that the worker kept
      s'@(env', vm', _) <- shardConfig "a" 1 >>= prepare
      worker s' $ void $ callseqFrom Generated (pure ()) vm' sequence'
      prepareOffers env'
      offers <- drainCandidates <$> readTVarIO (clusterOf env').candidates
      Set.fromList [ (c.target, Set.toList c.points) | c <- offers ] @?= Set.fromList [ (i, Set.toList (Set.fromList p)) | (i, p) <- groups ]
      assertBool "ends with its target" $ all (\c -> length c.txs == c.target + 1) offers
  , testCase "the log of covered points adds up, and names the call and the import behind a find" $
      withSystemTempDirectory "points" $ \dir -> do
        s@(env, vm, _) <- shardConfig "b" 1 >>= prepare
        let cluster = clusterOf env
            finds = atomically $ swapTVar cluster.attributed []
            wrote = map (either error id . eitherDecode . LBSC.pack) . lines <$> readFile (dir </> "points.jsonl")
            points v = maybe [] (\(PointSet ps) -> [ps]) (field "points" v)
        deployed <- Set.fromList <$> missingPoints env cluster.knownPoints
        deployed @?= mempty
        found <- withPointsLog env dir 1 finds $ do
          worker s $ void $ callseqFrom Generated (pure ()) vm [call "deposit" 99]
          prepareOffers env
          threadDelay 2500000
          worker s $ void $ callseqFrom (FromPool 5 1) (pure ()) vm opened
          Set.fromList <$> missingPoints env cluster.knownPoints <* prepareOffers env
        records <- wrote
        let ofType t = [ v | v <- records, field "type" v == Just (t :: Text) ]
            covered = concatMap points (ofType "points")
        -- the last one was written at the end, not at a full interval
        (length (ofType "start"), length covered) @?= (1, 2)
        sum (Set.size <$> covered) @?= Set.size (Set.unions covered)
        last covered @?= found
        -- both kinds of records have the same points, and the cluster still
        -- got its candidates
        Set.unions (concatMap points (ofType "find")) @?= Set.unions covered
        [ (field "import" v, field "prefix" v, field "index" v) | v <- ofType "find", not (Set.disjoint found (Set.unions (points v))) ] @?= [(Just (Just 5), Just 1, Just (1 :: Int)) :: (Maybe (Maybe Int), Maybe Int, Maybe Int)]
        assertBool "in order" $ let ats = [ a | v <- ofType "points", Just a <- [field "at" v] ] in ats == sort (ats :: [Double])
  , testCase "waits stay in place and are no foreign calls" $ do
      s@(env, vm, _) <- shardConfig "b" 1 >>= prepare
      let cluster = clusterOf env
          prefix = [call "deposit" 99, wait, wait, call "borrow" 74998]
      worker s $ do
        void $ callseqFrom Generated (pure ()) vm prefix
        c <- liftIO $ readTVarIO cluster.counters
        liftIO $ (c.sequenceCalls, c.waits, c.foreignCalls, C.foreignShare c) @?= (4, 2, 2, 1)
      prepareOffers env
      offers <- drainCandidates <$> readTVarIO cluster.candidates
      [ c.txs | c <- offers, c.target == 3 ] @?= [prefix]
  , testCase "a slow background thread loses the oldest findings and counts them" $ do
      cfg <- shardConfig "a" 1
      s@(env, vm, _) <- prepare cfg { clusterConf = (\c -> c { candidateQueueSize = 2 }) <$> cfg.clusterConf }
      let cluster = clusterOf env
      worker s $ forM_ [call "resetNoiseA" 0, call "addNoiseA" 0, call "deposit" 1, call "borrow" 1] $ \tx ->
        callseqFrom Generated (pure ()) vm [tx]
      findings <- toList <$> readTVarIO cluster.findings
      [ f.txs | f <- findings ] @?= [[call "deposit" 1], [call "borrow" 1]]
      dropped <- (.candidatesDropped) <$> readTVarIO cluster.counters
      assertBool "counted" $ dropped >= 1
  , testCase "the state survives a restart of the shard" $ withSystemTempDirectory "state" $ \dir -> do
      (env, _, _) <- shardConfig "b" 1 >>= prepare
      (env', _, _) <- shardConfig "b" 1 >>= prepare
      let path = dir </> "state.json"
          (old, new) = (clusterOf env, clusterOf env')
          s = ImportedSequence { number = 5, origin = "a", handler = "h", points = pts [1], txs = opened }
      atomically $ do
        writeTVar old.cursor 5
        writeTVar old.hubIdent (Just "hub")
        writeTVar old.imports (pure s)
        modifyTVar' old.pool (admit 10 4 "h" opened)
      saveState path "hash" old
      restoreState path "another hash" new >>= assertBool "says so" . isJust
      readTVarIO new.cursor >>= (@?= 0)
      restoreState path "hash" new >>= (@?= Nothing)
      readTVarIO new.cursor >>= (@?= 5)
      readTVarIO new.imports >>= (@?= pure s)
      poolCount <$> readTVarIO new.pool >>= (@?= 1)
  , testCase "unsent breaks of another build reach the hub" $ withSystemTempDirectory "state" $ \dir -> do
      [first, second, third] <- mapM (\n -> clusterOf . (\(env, _, _) -> env) <$> (shardConfig n 1 >>= prepare)) ["a", "b", "b"]
      let path = dir </> "state.json"
          break' = BreakReport { breakId = "id", handler = "h()", reason = Just "why", outcome = "no revert", logs = [], foundAt = 1, foundHow = Nothing, txs = opened }
          waiting shard = Map.keys <$> readTVarIO shard.collector.pending
      atomically $ modifyTVar' first.collector.pending (Map.insert "id" break')
      saveState path "old" first
      restoreState path "new" second >>= assertBool "says so" . isJust
      waiting second >>= (@?= ["id"])
      -- the hub is not there yet, and the shard restarts once more
      saveState path "new" second
      restoreState path "new" third >>= (@?= Nothing)
      atomically $ sendAgain third.collector
      waiting third >>= (@?= ["id"])
      atomically $ sendAgain second.collector
      waiting second >>= (@?= ["id"])
  , testCase "all shards of a build have the same state hash" $ do
      (envA, vmA, _) <- shardConfig "a" 1 >>= prepare
      (envB, vmB, _) <- shardConfig "b" 1 >>= prepare
      a <- buildReference envA vmA
      b <- buildReference envB vmB
      a @?= b
      assertBool "valid" $ validStateHash a.stateHash
  ]
  where
    breakIdOf breaks = case breaks of { b:_ -> b.breakId; [] -> "" }
    wait = Tx { call = NoCall, src = 0, dst = 0, gas = 0, gasprice = 0, value = 0, delay = (100, 7) }
    drainCandidates q = maybe [] (\(c, rest) -> c : drainCandidates rest) (popBest q)
    coverages env vm txs = runReaderT (go vm txs) env
      where go _ [] = pure []
            go v (tx:rest) = callCoverage v tx >>= \(reached, v') -> (reached :) <$> go v' rest
    candidatePoints cluster name = go =<< readTVarIO cluster.candidates
      where
        go q = case popBest q of
          Nothing -> assertFailure $ "no candidate for " <> T.unpack name
          Just (c, rest) | c.handler == name -> pure c.points
                         | otherwise -> go rest

-- * Breaks

-- | Execute sequences of breaks.sol on a shard with this section.
withBreaks :: (ClusterConf -> ClusterConf) -> ((Env, VM Concrete, GenDict) -> ([Tx] -> IO ()) -> IO a) -> IO a
withBreaks change action = do
  cfg <- shardConfig "a" 1
  s@(_, vm, _) <- prepareFile "cluster/breaks.sol" cfg
    -- it generates only one of the handlers
    { solConf = cfg.solConf { methodFilter = Whitelist ["Breaks.check(uint256)"] }
    , clusterConf = change <$> cfg.clusterConf }
  action s (worker s . void . callseqFrom Generated (pure ()) vm)

collectorOf :: Env -> C.BreakCollector
collectorOf env = maybe (error "no collector") id env.breakCollector

groupsOf :: Env -> IO (Set.Set (Text, Maybe Text, Int))
groupsOf env = do
  known <- readTVarIO (collectorOf env).known
  pure $ Set.fromList [ (k.report.handler, withoutNumbers <$> k.report.reason, k.hits) | k <- Map.elems known ]

breakTests :: TestTree
breakTests = testGroup "breaks"
  [ testCase "every reason of a handler counts, also when its test is over" $ withBreaks id $ \(env, _, _) execute -> do
      -- 1, 2 and 3 use the same gas
      execute [call "check" 3, call "check" 1, call "check" 9]
      execute [call "check" 2, call "check" 3, call "check" 3]
      groupsOf env >>= (@?= Set.fromList
        [ ("check(uint256)", Just "INV-01: debt", 3), ("check(uint256)", Just "INV-02: fees", 1)
        , ("check(uint256)", Just "INV-03: gone", 1) ])
      reports <- Map.elems <$> readTVarIO (collectorOf env).pending
      Set.fromList [ (b.reason, length b.txs) | b <- reports ]
        @?= Set.fromList [(Just "INV-01: debt", 1), (Just "INV-02: fees", 2), (Just "INV-03: gone", 1)]
      -- the events of the call are there although it reverted
      forM_ reports $ \b -> assertBool (show b.logs) $ "Note(\"seen\", 7)" `elem` b.logs && length b.logs == 2
      -- Echidna's own test still ends at its first failure
      tests <- traverse readIORef env.testRefs
      [ length t.reproducer | t <- tests, didFail t, isAssertionTest t, getAssertionFunctionName t == "check" ] @?= [1]
  , testCase "the three calls really use the same gas" $ withBreaks id $ \(env, vm, _) _ -> do
      used <- forM [1, 2, 3] $ \n -> do
        (_, after) <- runReaderT (execTx vm (call "check" n)) env
        pure (after.burned - vm.burned)
      length (Set.fromList used) @?= 1
  , testCase "the same assertion with other numbers is one group" $ withBreaks id $ \(env, _, _) execute -> do
      execute [call "compare" 1, call "compare" 2, call "compare" 1234]
      groupsOf env >>= (@?= Set.fromList [("compare(uint256)", Just "Invalid: #!=#, reason: INV-04: equal", 3)])
  , testCase "of several assertion texts the last one is the reason, all are stored" $ withBreaks id $ \(env, _, _) execute -> do
      execute [call0 "late"]
      groupsOf env >>= (@?= Set.fromList [("late()", Just "INV-06: failed", 1)])
      [b] <- Map.elems <$> readTVarIO (collectorOf env).pending
      b.logs @?= ["AssertFail(\"INV-05: only mentioned\")", "AssertFail(\"INV-06: failed\")"]
  , testCase "a break in a handler that this shard does not generate" $ withBreaks id $ \(env, _, _) execute -> do
      let cluster = clusterOf env
      isOwnCall cluster (call0 "always") @?= False
      execute [call0 "always"]
      groupsOf env >>= (@?= Set.fromList [("always()", Just "INV-07: always", 1)])
  , testCase "without a reason: one report per shard, unknown" $ withBreaks id $ \(env, _, _) execute -> do
      execute [call "silent" 1, call "silent" 2, call "silent" 0]
      groupsOf env >>= (@?= Set.fromList [("silent(uint256)", Nothing, 2)])
      summary <- atomically $ breakSummary (collectorOf env)
      summary @?= "break groups: 0, breaks with unknown reason: 1"
  , testCase "a foundry worker reports the same, whether its runs are played in Rust or not" $ when Evm2.available $ do
      cfg <- shardConfig "a" 1
      let campaign foundryRuns foundryBatch = do
            (env, vm, dict) <- prepareFile "cluster/breaks.sol" cfg
              { solConf = cfg.solConf { methodFilter = Whitelist ["Breaks.check(uint256)", "Breaks.never(uint256)"] }
              , campaignConf = cfg.campaignConf { cores = [Foundry, Echidna], workers = Just 2, engine = FastEvm, seqLen = 10, shrinkLimit = 0, engineCheck = 20, foundryRuns, foundryBatch } }
            -- only the first of the two works. With two kinds a break says which one found it
            bus <- newBroadcastTChanIO
            stateRef <- newIORef initialWorkerState
            runAgent (FuzzerAgent 0 0 vm dict [] 6000 stateRef True) bus env
            state <- readIORef stateRef
            groups <- groupsOf env
            -- the first sequence of each group, and how it was found
            reports <- Map.map (\b -> (b.handler, b.reason, b.outcome, b.logs, b.foundHow, b.txs)) <$> readTVarIO (collectorOf env).pending
            executed <- readTVarIO (collectorOf env).executed
            counters <- readTVarIO (clusterOf env).counters
            offers <- (,) . length <$> readTVarIO (clusterOf env).findings <*> (queueSize <$> readTVarIO (clusterOf env).candidates)
            notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
            let numberOf what = Map.findWithDefault 0 what notes
            pure ((groups, reports, (state.ncalls, state.ncallseqs, executed, counters.sequenceCalls, counters.foreignCalls), offers), numberOf)
      (steps, _) <- campaign StepByStep Nothing
      let (groups, _, _, _) = steps
      -- the test of a handler is over after its first failure, its other reasons still count
      assertBool (show groups) $ length groups >= 2 && sum [ hits | (_, _, hits) <- toList groups ] > length groups
      let (_, reports, _, _) = steps
      [ how | (_, _, _, _, how, _) <- toList reports ] @?= replicate (length reports) (Just "foundry worker, new sequence")
      (whole, wholeNumber) <- campaign WholeRuns (Just 0)
      whole @?= steps
      assertBool "no run stayed in Rust" $ wholeNumber "evm2: runs of foundry workers that stayed in Rust" > 20
      (both, bothNumber) <- campaign BothWays Nothing
      both @?= steps
      assertBool "nothing was compared" $ bothNumber "evm2: runs compared, in Rust and here" > 100
      bothNumber "evm2: DIFFERENT: a run in Rust" @?= 0
  , testCase "isolated and connected give the same groups" $ withSystemTempDirectory "isolated" $ \dir -> do
      let campaign :: ([Tx] -> IO ()) -> IO ()
          campaign execute = do
            execute [call "check" 0, call "compare" 5, call0 "always"]
            execute [call "check" 1, call "compare" 6, call "check" 0]
          files = map (dir </>) ["hub", "one"]
          groups path = do
            (l, st) <- openRecords path "" >>= either assertFailure pure
            closeLog l
            pure $ fmap (\g -> (g.key, g.reports, sum g.hits, isJust g.minimized)) st.breaks
          section c = c { stateDir = Just (dir </> "one"), statsInterval = 1, minimizerBudget = 100, minimizerShare = 1 }
          -- calls that pay for the minimizations
          afford env = atomically $ do
            modifyTVar' (collectorOf env).executed (+ 100000)
            forM_ env.cluster $ \c -> modifyTVar' c.counters $ \n -> n { checkCalls = n.checkCalls + 100000 }
      testHub (dir </> "hub") id $ \port -> do
        writeFile (dir </> "token") (T.unpack token0)
        withBreaks (\c -> (section c) { hub = "ws://127.0.0.1:" <> T.pack (show port), tokenFile = Just (dir </> "token"), stateDir = Just (dir </> "two") }) $
          \(env, _, _) execute -> withClusterAgent env $ do
            campaign execute >> afford env
            eventually "minimized" $ (== 4) . length . filter (".json" `isSuffixOf`) <$> listDirectory (dir </> "hub/breaks/minimized")
      withBreaks (\c -> (section c) { isolated = True }) $ \(env, _, _) execute -> do
        assertBool "no cluster" $ not (isJust env.cluster)
        withClusterAgent env $ do
          campaign execute >> afford env
          eventually "minimized" $ (== 4) . length . filter (".json" `isSuffixOf`) <$> listDirectory (dir </> "one/breaks/minimized")
      [connected, alone] <- mapM groups files
      connected @?= alone
      Set.fromList [ (reports, hits, minimized) | (_, reports, hits, minimized) <- Map.elems alone ] @?= Set.fromList [(1, 1, True), (1, 2, True)]
      length alone @?= 4
      listDirectory (dir </> "one/breaks/reproducers") >>= (@?= 4) . length
  , testCase "after a restart the same breaks land in the same groups" $ withSystemTempDirectory "isolated" $ \dir -> do
      let once = withBreaks (\c -> c { isolated = True, stateDir = Just dir }) $ \(env, _, _) execute ->
            withClusterAgent env $ execute [call "check" 0, call "compare" 5]
          state = do
            (l, st) <- openRecords dir "" >>= either assertFailure pure
            st <$ closeLog l
      once
      before <- state
      once
      after <- state
      Map.keys after.breaks @?= Map.keys before.breaks
      ([ sum g.hits | g <- Map.elems before.breaks ], [ sum g.hits | g <- Map.elems after.breaks ]) @?= ([1, 1], [2, 2])
  , testCase "a replay tells whether the check is still reached" $ withBreaks id $ \(env, _, _) _ -> do
      let replay tx reason = replayBreak env (collectorOf env) BreakReport
            { breakId = "1", handler = handlerOf tx, reason, outcome = "", logs = [], txs = [call "check" 9, tx], foundAt = 0, foundHow = Nothing }
          verdict = either (error . T.unpack) (\r -> (r.failure >>= (.reason), r.outcome, r.reachedCheck))
      (\(failing, _, _) -> failing) . verdict <$> replay (call "check" 1) (Just "INV-02: fees") >>= (@?= Just "INV-02: fees")
      verdict <$> replay (call "never" 1) (Just "INV-08: never") >>= (@?= (Nothing, "no revert", Just True))
      verdict <$> replay (call "never" 1) (Just "INV-07: always") >>= (@?= (Nothing, "no revert", Just False))
      verdict <$> replay (call "never" 1) (Just "Invalid: 3!=4, reason: INV-08: never") >>= (@?= (Nothing, "no revert", Just True))
      verdict <$> replay (call "never" 1) Nothing >>= (@?= (Nothing, "no revert", Nothing))
      verdict <$> replay (call "never" 1) (Just "a text that is nowhere") >>= (@?= (Nothing, "no revert", Nothing))
      gone <- replay (call "never" 1) { dst = 0xdead } (Just "INV-08: never")
      gone @?= Left "a contract that it calls is not deployed any more"
  , testCase "the lines of a check" $ do
      let source = BSC.unlines
            [ "string constant A_01 = \"A-01: first\";"       -- 1
            , "// A_01 is explained here"
            , "fl.t(ok, A_01);"                                 -- 3
            , "if (big)"
            , "  fl.eq("                                        -- 5
            , "    a, // the one side"
            , "    b,"
            , "    string(abi.encodePacked(TAG, \"both sides are equal\"))"
            , "  );"                                            -- 9
            , "fl.t(x, string(abi.encodePacked(\"value is \", s)));" ]
          at = fmap (map snd) . checkLines [("a.sol", source)]
      at "A-01: first" @?= Just [3]
      at "Invalid: 5!=6, reason: X | both sides are equal" @?= Just [5 .. 9]
      at "value is 12" @?= Nothing    -- too short to be sure
      at "something else entirely" @?= Nothing
  , testCase "what becomes of breaks on another build" $ do
      let stored name reason = StoredBreak
            { break' = BreakReport { breakId = name, handler = "h()", reason = Just reason, outcome = "", logs = [], txs = [call0 "h"], foundAt = 0, foundHow = Nothing }
            , shard = "a", run = "r" }
          old = [ LogHub "g1", LogReference build0, LogBreak (stored "1" "A-01: a"), LogBreak (stored "2" "A-01: a")
                , LogBreak (stored "3" "B-01: b"), LogBreak (stored "4" "C-01: c") , LogBreak (stored "5" "D-01: d") ]
          replayed failure = Right BreakReplay { failure, outcome = "no revert", reachedCheck = Just True }
          failing reason = replayed (Just C.FailedCall { reason = Just reason, outcome = "x", logs = [] })
          carried = carryOver "g2" build0 { buildHash = "0xc" } "c0ffee" 5
            (Map.fromList [("1", replayed Nothing), ("2", failing "A-01: a"), ("3", failing "B-02: other"), ("4", replayed Nothing)]) old
          after = foldl (flip applyRecord) (emptyHub "g2") carried.records
          number reason = groupId (breakKey "h()" (Just reason) "")
          states entries = Map.fromList [ (e.group, (e.state, e.linked)) | e@StateSet {} <- entries ]
      Map.size after.breaks @?= 5
      states carried.entries @?= Map.fromList
        [ (number "A-01: a", (Open, Nothing))    -- one of its breaks is enough
        , (number "B-01: b", (Changed, Just (number "B-02: other")))
        , (number "B-02: other", (Open, Just (number "B-01: b")))
        , (number "C-01: c", (NotReproduced, Nothing))
        , (number "D-01: d", (Open, Nothing)) ]  -- not checked
      -- the groups as --cluster-status gets them
      let shown hits entries = case annotate entries (object ["breaks" .= [object ["group" .= number r, "reports" .= (1 :: Int), "hits" .= (h :: Int)] | (r, h) <- hits]]) of
            Object o | Just (Array gs) <- KeyMap.lookup "breaks" o ->
              [ (field' "group" g, field' "state" g, field' "failed_again" g) | g <- foldr (:) [] gs ]
            _ -> []
          field' name = \case Object g -> KeyMap.lookup name g; _ -> Nothing
          note = Note { group = number "D-01: d", note = "seen", by = "me", at = 6 }
          line r state again = (Just (String (number r)), Just (String state), Just (Bool again))
      shown [("C-01: c", 1), ("D-01: d", 1)] (carried.entries <> [note]) @?= [line "D-01: d" "open" False, line "C-01: c" "not reproduced" False]
      -- a group that was gone and fails again is open, and the first one
      shown [("D-01: d", 1), ("C-01: c", 2)] carried.entries @?= [line "C-01: c" "open" True, line "D-01: d" "open" False]
  , testCase "a shard without a cluster section collects nothing" $ do
      (env, _, _) <- prepareFile "cluster/breaks.sol" testConfig { solConf = (testConfig.solConf) { testMode = "assertion", disableSlither = True } }
      assertBool "no collector" $ not (isJust env.breakCollector)
  ]
  where call0 name = basicTx name [] 0x10000 testConfig.solConf.contractAddr 12500000 (0, 0)

-- * Over the network

testHub :: FilePath -> (HubOptions -> HubOptions) -> (Int -> IO a) -> IO a
testHub dir change action = do
  port <- newEmptyMVar
  let options = change (defaultHubOptions dir token0)
        { port = 0, statusInterval = 0.2, logLine = const (pure ())
        , conf = HubConf { reservationTimeout = 600, allowUnproven = False } }
  Async.withAsync (runHub options (putMVar port)) $ \hub -> do
    p <- Async.race (Async.wait hub) (takeMVar port) >>= either (const $ assertFailure "the hub stopped") pure
    action p

-- | Poll until the condition holds.
eventually :: String -> IO Bool -> Assertion
eventually what condition = do
  r <- timeout 30000000 loop
  when (r /= Just ()) $ assertFailure $ "did not happen: " <> what
  where loop = condition >>= \ok -> unless ok (threadDelay 50000 >> loop)

-- | Run a fuzz worker of this shard next to its network thread.
fuzzing :: FilePath -> (EConfig -> EConfig) -> Text -> Int -> (Env -> IO a) -> IO a
fuzzing = fuzzingFile "cluster/lending.sol"

fuzzingFile :: FilePath -> FilePath -> (EConfig -> EConfig) -> Text -> Int -> (Env -> IO a) -> IO a
fuzzingFile = fuzzingWith withClusterAgent

fuzzingWith :: (forall b. Env -> IO b -> IO b) -> FilePath -> FilePath -> (EConfig -> EConfig) -> Text -> Int -> (Env -> IO a) -> IO a
fuzzingWith agentFor file dir change name port action = do
  cfg <- shardConfig (T.unpack name) port
  (env, vm, dict) <- prepareFile file $ change cfg
    { clusterConf = (\c -> c { tokenFile = Just (dir </> "token"), stateDir = Just (dir </> T.unpack name) }) <$> cfg.clusterConf }
  writeFile (dir </> "token") (T.unpack token0)
  stateRef <- newIORef initialWorkerState
  let agent = FuzzerAgent
        { fuzzerId = 0, covSlot = 0, initialVm = vm, initialDict = dict, initialCorpus = []
        , testLimit = maxBound, stateRef, emitStopEvent = False }
  agentFor env $ Async.withAsync (runAgent agent env.bus env) $ \_ -> action env

status :: Env -> IO HubStatus
status env = readTVarIO (clusterOf env).hubStatus

callsDone :: Env -> IO Int
callsDone env = (.sequenceCalls) <$> readTVarIO (clusterOf env).counters

networkTests :: TestTree
networkTests = testGroup "network"
  [ testCase "a shard joins later if the RPC did not answer for its initial state at the start" $
      withSystemTempDirectory "cluster" $ \dir -> testHub (dir </> "hub") id $ \port -> do
        asked <- newIORef (0 :: Int)
        let slow :: Env -> IO b -> IO b
            slow env = withClusterAgentUsing (\vm -> do
              n <- atomicModifyIORef' asked (\n -> (n + 1, n + 1))
              if n <= 2 then pure (Left "the RPC did not answer in time") else hashInitialState env vm) env
        fuzzingWith slow "cluster/lending.sol" dir id "a" port $ \env -> do
          eventually "joined" $ (== Connected) <$> status env
          readIORef asked >>= (@?= 3)
          calls <- callsDone env
          eventually "fuzzing" $ (> calls) <$> callsDone env
          eventually "saves its place" $ doesFileExist (dir </> "a" </> "state.json")
        -- the hash is known now, and not computed again
        readIORef asked >>= (@?= 3)
  , testCase "fuzzing goes on without the hub, and the shard comes back to it" $
      withSystemTempDirectory "cluster" $ \dir -> do
        -- both hubs must use the same port
        port <- testHub (dir </> "probe") id pure
        let samePort o = HubOptions
              { dataDir = o.dataDir, token = o.token, host = o.host, port, tls = o.tls, insecure = o.insecure
              , conf = o.conf, helloTimeout = o.helloTimeout, maxConnections = o.maxConnections, statusInterval = o.statusInterval, logLine = o.logLine }
        fuzzing dir id "a" port $ \env -> do
          let cluster = clusterOf env
          calls0 <- callsDone env
          eventually "fuzzing before there is a hub" $ (> calls0 + 200) <$> callsDone env
          testHub (dir </> "hub") samePort $ \_ -> do
            eventually "connected" $ (== Connected) <$> status env
            eventually "a sequence was accepted" $ (> 0) . (.accepted) <$> readTVarIO cluster.counters
          eventually "noticed" $ (/= Connected) <$> status env
          calls1 <- callsDone env
          eventually "fuzzing after the hub died" $ (> calls1 + 200) <$> callsDone env
          -- a break found in the meantime
          atomically $ modifyTVar' cluster.collector.pending $ Map.insert "b1"
            C.BreakReport { breakId = "b1", handler = "h", reason = Nothing, outcome = "o", logs = [], foundAt = 0, foundHow = Nothing, txs = opened }
          testHub (dir </> "hub") samePort $ \_ -> do
            eventually "connected again" $ (== Connected) <$> status env
            eventually "the break arrived" $ null <$> readTVarIO cluster.collector.pending
            files <- filter (".json" `isSuffixOf`) <$> listDirectory (dir </> "hub" </> "breaks")
            length files @?= 1
            -- the other shard gets what was accepted before the restart
            fuzzing dir id "b" port $ \envB ->
              eventually "b imports it" $ (> 0) . (.importsReplayed) <$> readTVarIO (clusterOf envB).counters
  , testCase "two shards find a bug that needs both" $ handoff id id
  , testGroup "shards with different engines work together" $ if not Evm2.available then [] else
      [ testCase "hevm shares, evm2 uses" $ handoff (with Hevm) (with FastEvm)
      , testCase "evm2 shares, hevm uses" $ handoff (with FastEvm) (with Hevm) ]
  , testCase "a wrong token is refused, and fuzzing goes on" $ withSystemTempDirectory "cluster" $ \dir ->
      testHub (dir </> "hub") (\o -> o { token = "a different token here" }) $ \port ->
        fuzzing dir id "a" port $ \env -> do
          eventually "refused" $ (== Refused "wrong token") <$> status env
          calls <- callsDone env
          eventually "fuzzing" $ (> calls + 200) <$> callsDone env
  , testCase "a silent connection is closed after the hello timeout" $ withSystemTempDirectory "cluster" $ \dir ->
      testHub (dir </> "hub") (\o -> o { helloTimeout = 0.3 }) $ \port -> do
        let silent = withHubConnection (HubAddress False "127.0.0.1" port) Nothing $ \conn ->
              receiveJSON conn :: IO HubMessage
        r <- timeout 5000000 (Async.waitCatch =<< Async.async silent)
        assertBool "closed" $ maybe False (either (const True) (const False)) r
  , testCase "too much data before the hello is refused" $ withSystemTempDirectory "cluster" $ \dir ->
      testHub (dir </> "hub") id $ \port -> do
        let flood = withHubConnection (HubAddress False "127.0.0.1" port) Nothing $ \conn -> do
              sendJSON conn (T.replicate 1000000 "x")
              receiveJSON conn :: IO HubMessage
        r <- timeout 5000000 (Async.waitCatch =<< Async.async flood)
        assertBool "closed" $ maybe False (either (const True) (const False)) r
  , testCase "TLS works with the pinned CA and fails with any other certificate" $
      withSystemTempDirectory "cluster" $ \dir -> do
        makeCertificate dir "good" "127.0.0.1"
        makeCertificate dir "evil" "127.0.0.1"
        makeCertificate dir "name" "10.9.9.9"
        let serve name = \o -> o { tls = Just name }
            load name = loadServerTls (dir </> name <> ".pem") (dir </> name <> ".key") >>= either assertFailure pure
            connect port ca = do
              r <- timeout 10000000 $ Async.waitCatch =<< Async.async (withHubConnection (HubAddress True "127.0.0.1" port) (Just (dir </> ca <> "-ca.pem")) $ \conn -> do
                sendJSON conn (helloFrom "a")
                receiveJSON conn :: IO HubMessage)
              pure $ case r of { Just (Right Welcome {}) -> True; _ -> False }
        good <- load "good"
        name <- load "name"
        testHub (dir </> "hub") (serve good) $ \port -> do
          connect port "good" >>= assertBool "pinned CA"
          connect port "evil" >>= assertBool "wrong CA" . not
        testHub (dir </> "hub2") (serve name) $ \port ->
          connect port "name" >>= assertBool "wrong host" . not
  , testCase "the hub needs TLS beyond loopback" $ withSystemTempDirectory "cluster" $ \dir -> do
      r <- Async.waitCatch =<< Async.async (runHub (defaultHubOptions dir token0) { host = "0.0.0.0", port = 0 } (const $ pure ()))
      assertBool "refused" $ either (const True) (const False) r
  ]
  where
  with engine cfg = cfg { campaignConf = cfg.campaignConf { engine } } :: EConfig
  -- b has fire(), so only b can find it, and only with an import of a
  handoff changeA changeB = withSystemTempDirectory "cluster" $ \dir ->
    testHub (dir </> "hub") id $ \port -> do
      let only names cfg = cfg { solConf = cfg.solConf { methodFilter = Whitelist names } }
          start = fuzzingFile "cluster/handoff.sol" dir
      start (changeA . only ["Handoff.first()", "Handoff.second()"]) "a" port $ \envA ->
        start (changeB . only ["Handoff.fire()"]) "b" port $ \envB -> do
          eventually "break" $ do
            tests <- traverse readIORef envB.testRefs
            pure $ any (\t -> isAssertionTest t && didFail t && getAssertionFunctionName t == "fire") tests
          eventually "the hub has it" $ any (".json" `isSuffixOf`) <$> listDirectory (dir </> "hub" </> "breaks")
          forM_ [envA, envB] $ \env -> do
            c <- readTVarIO (clusterOf env).counters
            c.importMismatches @?= 0

-- | A CA and a certificate for the address, made with openssl.
makeCertificate :: FilePath -> String -> String -> IO ()
makeCertificate dir name address = do
  let file suffix = dir </> name <> suffix
      quiet args = do
        (code, _, err) <- readProcessWithExitCode "openssl" args ""
        when (show code /= "ExitSuccess") $ assertFailure $ "openssl: " <> err
  writeFile (file ".ext") $ "subjectAltName=IP:" <> address <> "\n"
  quiet ["req", "-x509", "-newkey", "rsa:2048", "-nodes", "-days", "2", "-subj", "/CN=" <> name <> " CA"
        , "-keyout", file "-ca.key", "-out", file "-ca.pem"]
  quiet ["req", "-newkey", "rsa:2048", "-nodes", "-subj", "/CN=" <> address, "-keyout", file ".key", "-out", file ".csr"]
  quiet ["x509", "-req", "-days", "2", "-in", file ".csr", "-CA", file "-ca.pem", "-CAkey", file "-ca.key"
        , "-CAcreateserial", "-extfile", file ".ext", "-out", file ".pem"]
