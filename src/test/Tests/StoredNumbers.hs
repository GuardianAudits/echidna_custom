-- | The numbers that workers of deep kinds remember from the storage, and where they put
-- them, see 'Echidna.Execution.withStoredValue'.
module Tests.StoredNumbers (storedNumbersTests) where

import Control.Monad (forM_, replicateM)
import Control.Monad.Random.Strict (MonadRandom, Rand, StdGen, evalRand, getRandom, getRandomR, mkStdGen)
import Control.Monad.State.Strict (evalStateT, runStateT)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.List (foldl')
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set qualified as Set
import Data.Vector qualified as V
import Data.Yaml qualified as Y
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, chooseInt, chooseInteger, conjoin, counterexample, elements, forAll, listOf, oneof, testProperty, vectorOf, (===))

import EVM (cheatCode)
import EVM.ABI (AbiType(..), AbiValue(..), abiValueType)
import EVM.Types (Addr, Contract(..), Expr(ConcreteStore), W256)

import Echidna.ABI (GenDict(..), emptyDict, shrinkAbiValue)
import Echidna.Config (defaultConfig)
import Echidna.Evm2 (slotBefore)
import Echidna.Execution (injectStoredValue, maxStoredDepth, withStoredValue)
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Types (emptyAccount)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState, rulesFor)
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Core (CoreKind(..), Rules(..), isDeep, rulesOf)
import Echidna.Types.Stored
import Echidna.Types.Tx (Tx, basicTx)
import Echidna.UI (withEarlier, withoutCounts)

storedNumbersTests :: TestTree
storedNumbersTests = testGroup "Stored numbers"
  [ testGroup "What is remembered"
      [ testCase "the newest first, each value once at its last write" $ do
          rememberStored [] [3, 2, 1] @?= [3, 2, 1]
          rememberStored [5, 4] [] @?= [5, 4]
          rememberStored [5, 4] [3, 2, 1] @?= [5, 4, 3, 2, 1]
          rememberStored [1, 9, 1, 3] [3, 2, 1] @?= [1, 9, 3, 2]
      , testCase "200 values, and no more than so many of one call are looked at" $ do
          rememberStored [0xa, 0xb] [1000 .. 1199] @?= [0xa, 0xb] <> [1000 .. 1197]
          rememberStored [1000 .. 1299] [1, 2, 3] @?= [1000 .. 1199]
          -- the cut comes before doubles are taken out
          rememberStored (replicate 199 7 <> [8, 9]) [1, 2] @?= [7, 8, 1, 2]
      , testCase "zeros never, and without stored.byWriteKind all in one list, in the order of the writes" $
          noteStoredPool False 200 [(0, 5), (7, 0), (3, 4), (0, 6), (9, 5)] StoredPool { updated = [4, 1], fresh = [] }
            @?= StoredPool { updated = [5, 4, 6, 1], fresh = [] }
      ]

  , testGroup "What is remembered, with stored.byWriteKind"
      [ testCase "what was overwritten and what is new, apart" $ do
          let note = noteStoredPool True 200
          note [] emptyStoredPool @?= emptyStoredPool
          note [(0, 5), (7, 0), (3, 4), (0, 6), (0, 5), (1, 4)] emptyStoredPool @?= StoredPool { updated = [4], fresh = [5, 6] }
          note [(0, 7), (1, 2)] StoredPool { updated = [3, 2], fresh = [6, 5] } @?= StoredPool { updated = [2, 3], fresh = [7, 6, 5] }
          -- a value is in one of them only
          note [(1, 5)] StoredPool { updated = [3], fresh = [6, 5] } @?= StoredPool { updated = [5, 3], fresh = [6] }
          note [(0, 3)] StoredPool { updated = [3], fresh = [6] } @?= StoredPool { updated = [3], fresh = [6] }
      , testCase "four fifths of the places for one, a fifth for the other, and what is left for both" $
          forM_ [ ((0, 100), (0, 100)), ((100, 0), (100, 0)), ((0, 300), (0, 200)), ((300, 0), (200, 0))
                , ((170, 100), (160, 40)), ((100, 30), (100, 30)), ((190, 20), (180, 20)), ((50, 190), (50, 150)) ] $ \((overwritten, new), wanted) -> do
            let writes = [ (1, n) | n <- take overwritten [1000 .. 1999] ] <> [ (0, n) | n <- take new [5000 .. 5999] ]
                -- at once, and one by one from the last
                atOnce = noteStoredPool True 200 writes emptyStoredPool
                oneByOne = foldr (\write -> noteStoredPool True 200 [write]) emptyStoredPool writes
            sizes atOnce @?= wanted
            sizes oneByOne @?= wanted
            atOnce @?= StoredPool { updated = take (fst wanted) [1000 .. 1999], fresh = take (snd wanted) [5000 .. 5999] }
      , testCase "a value that has no place among the overwritten ones can be a new one" $ do
          let pool = noteStoredPool True 200 ((0, 200) : [ (0, n) | n <- [1001 .. 1039] ]) StoredPool { updated = [1 .. 200], fresh = [] }
          pool @?= StoredPool { updated = [1 .. 160], fresh = 200 : [1001 .. 1039] }
      , testProperty "never too many, never twice, never zero" $
          forAll (listOf $ listOf $ (,) <$> chooseInt (0, 3) <*> chooseInt (0, 30)) $ \calls ->
            let note pool call = noteStoredPool True 10 [ (fromIntegral old, fromIntegral new) | (old, new) <- call ] pool
                every = [ pool.updated <> pool.fresh | pool <- scanl note emptyStoredPool calls ]
            in conjoin [ counterexample (show values) $ length values <= 10 && 0 `notElem` values && Map.size (Map.fromList $ (, ()) <$> values) == length values | values <- every ]
      ]

  , testProperty "with and without stored.byWriteKind the same is remembered as by the plain rules" $
      -- few values, so that they are written twice, in both ways, and are in the pool already
      let call = listOf $ (,) <$> (fromIntegral <$> chooseInt (0, 2)) <*> (fromIntegral <$> chooseInt (0, 40)) :: Gen [(W256, W256)]
          size = chooseInt (0, 25)
      in forAll ((,) <$> elements [False, True] <*> size) $ \(kindBefore, capBefore) -> forAll (listOf call) $ \earlier ->
        forAll (vectorOf 10 $ (,) <$> size <*> call) $ \next ->
          let pool = foldl' (flip $ plainStoredPool kindBefore capBefore) emptyStoredPool earlier
          in conjoin
            [ counterexample (show (byWriteKind, cap, writes, pool)) $
                noteStoredPool byWriteKind cap writes pool === plainStoredPool byWriteKind cap writes pool
            | byWriteKind <- [False, True], (cap, writes) <- next ]

  , testGroup "What is drawn"
      [ testCase "one overwritten value is not most of what is drawn beside 40 new ones" $ do
          let shares pool = length $ filter (== Just True) $ fmap snd <$> many 2000 (drawStoredValue pool)
          -- 4 of 44, where a fixed share of four fifths would be 1600
          shares StoredPool { updated = [1], fresh = [1001 .. 1040] } `isBetween` (100, 280)
          -- as many of both: four fifths
          shares StoredPool { updated = [1 .. 40], fresh = [1001 .. 1040] } `isBetween` (1500, 1700)
      , testCase "with values of one sort only these, and with none nothing" $ do
          many 100 (drawStoredValue emptyStoredPool) @?= replicate 100 Nothing
          (fmap snd <$> many 100 (drawStoredValue StoredPool { updated = [1 .. 9], fresh = [] })) @?= replicate 100 (Just True)
          (fmap snd <$> many 100 (drawStoredValue StoredPool { updated = [], fresh = [1 .. 9] })) @?= replicate 100 (Just False)
      , testCase "half from the newest 50, for new ones too" $
          forM_ [StoredPool { updated = [1 .. 200], fresh = [] }, StoredPool { updated = [], fresh = [1 .. 200] }] $ \pool ->
            -- a half, and a quarter of the other half
            length [ () | Just (n, _) <- many 2000 $ drawStoredValue pool, n <= 50 ] `isBetween` (1150, 1350)
      , testCase "a sum or a difference is of two values of one sort" $ do
          let big' = 2 ^ (100 :: Int)
              made = many 5000 $ drawStoredValueWith True StoredPool { updated = [big', 2 * big'], fresh = [1 .. 40] }
              ofBig = [ n | Just (n, True) <- made ]
              ofSmall = [ n | Just (n, False) <- made ]
          assertBool "mixed" $ all ((== 0) . (`mod` big')) ofBig && all (<= 80) ofSmall
          assertBool "no sum" $ 3 * big' `elem` ofBig && any (> 40) ofSmall
      ]

  , testGroup "New lowest and highest values"
      [ testProperty "without stored.byWriteKind as in version 5.0" $
          forAll (listOf writesOf) $ \calls ->
            conjoin $ zipWith (===)
              (ended <$> scanl (\(st, _) -> stepSlotExtrema False 6 3 12 st) (noSlotExtrema, False) calls)
              (ended <$> scanl (\(st, _) -> extrema50 6 3 12 st) (noSlotExtrema, False) calls)
      , testProperty "the limits hold, whatever is written" $
          forAll (elements [False, True]) $ \byWriteKind -> forAll (listOf writesOf) $ \calls ->
            conjoin
              [ counterexample (show slots) $ Map.size slots <= 6 && total <= 12 && total == sum [ count | (_, _, count) <- Map.elems slots ]
                  && and [ low <= high && count <= 3 | (low, high, count) <- Map.elems slots ]
                  && and [ addr /= cheats | (addr, _) <- Map.keys slots ]
              | (slots, total) <- scanl (\st -> fst . stepSlotExtrema byWriteKind 6 3 12 st) noSlotExtrema calls ]
      , testProperty "with the budget spent nothing changes" $
          forAll writesOf $ \writes -> let spent = (Map.singleton (1, 1) (5, 5, 12), 12) in
            conjoin [ stepSlotExtrema byWriteKind 6 20 12 spent writes === (spent, False) | byWriteKind <- [False, True] ]
      , testProperty "with it new entries never take a place" $
          forAll (listOf $ (,) <$> chooseInt (0, 5000) <*> chooseInt (1, 1000)) $ \entries ->
            stepSlotExtrema True 512 48 384 noSlotExtrema [ (1, fromIntegral slot, 0, fromIntegral new) | (slot, new) <- entries ] === (noSlotExtrema, False)
      , testCase "so a slot that is overwritten after many of them still gets one" $ do
          let flood = [ (1, slot, 0, 7) | slot <- [1 .. 600] ]
              late = [(2, 1, 4, 300)]
              after byWriteKind = fst $ stepSlotExtrema byWriteKind 512 48 384 (fst $ stepSlotExtrema byWriteKind 512 48 384 noSlotExtrema flood) late
          Map.lookup (2, 1) (fst $ after False) @?= Nothing
          Map.size (fst $ after False) @?= 512
          -- with the orders of both values
          after True @?= (Map.singleton (2, 1) (3, 9, 0), 0)
      , testCase "one that is known goes on with every kind of write" $ do
          let known = fst $ step noSlotExtrema (4, 5)
              step st (old, new) = stepSlotExtrema True 512 48 384 st [(1, 1, old, new)]
          known @?= (Map.singleton (1, 1) (3, 3, 0), 0)
          step known (5, 6) @?= (known, False)
          step known (5, 0) @?= ((Map.singleton (1, 1) (0, 3, 1), 1), True)
          step (fst $ step known (5, 0)) (0, 300) @?= ((Map.singleton (1, 1) (0, 9, 2), 2), True)
          -- one that is not does not come in by being cleared
          step noSlotExtrema (5, 0) @?= (noSlotExtrema, False)
      , testCase "orders of magnitude" $
          map bitBucket [0, 1, 2, 3, 4, 255, 256, maxBound] @?= [0, 1, 2, 2, 3, 8, 9, 256]
      , testCase "orders of magnitude around every power of two, as by division" $
          forM_ (0 : maxBound : concat [ [2 ^ k - 1, 2 ^ k, 2 ^ k + 1] | k <- [0 .. 255 :: Int] ]) $ \n ->
            (n, bitBucket n) @?= (n, bitBucket50 n)
      , testProperty "orders of magnitude of any values, as by division" $
          -- of every size: nearly all numbers below 2^256 have more than 240 bits
          forAll (vectorOf 5 $ chooseInt (0, 256) >>= \bits -> chooseInteger (0, 2 ^ bits - 1)) $ \ns ->
            map (bitBucket . fromInteger) ns === map (bitBucket50 . fromInteger) ns
      , testCase "what a slot held: in the contract, else on the live chain, else zero" $ do
          let contract = emptyAccount { storage = ConcreteStore $ Map.fromList [(1, 11), (2, 0)] } :: Contract
              live slot = Map.lookup slot $ Map.fromList [(1, 21), (2, 22), (3, 23)]
          map (slotBefore (Just contract) live) [1 .. 4] @?= [11, 0, 23, 0]
          map (slotBefore Nothing (const Nothing)) [1, 2] @?= [0, 0]
      ]

  , testGroup "Counters"
      [ testCase "writes by their kind, without those of cheatcodes" $
          countWrites [(1, 1, 0, 5), (1, 2, 0, 5), (1, 3, 4, 5), (1, 4, 4, 0), (cheats, 1, 0, 1)] mempty
            @?= mempty { writesNew = 2, writesUpdate = 1, writesClear = 1 }
      , testCase "draws, and they change nothing" $ do
          let calls stats pool arguments =
                drawn 1 $ runStateT (replicateM 400 $ withStoredValue $ txOf arguments) (worker stats pool)
              worker stats pool = (deepWorker 0.5 True) { storedValues = pool, storedStats = stats } :: WorkerState
              small = StoredPool { updated = [300], fresh = [400] }
              counted pool arguments = do
                let (made, end) = calls (Just mempty) pool arguments
                    (made', end') = calls Nothing pool arguments
                made @?= made'
                end'.storedStats @?= Nothing
                maybe (assertFailure "nothing was counted") pure end.storedStats
          fits <- counted small [uint 256 1]
          (fits.drawsInjected + fits.drawsMissedFit) `isBetween` (150, 250)
          fits.drawsUpdated + fits.drawsFresh @?= fits.drawsInjected
          assertBool "only one sort" $ fits.drawsUpdated > 0 && fits.drawsFresh > 0
          (fits.drawsMissedFit, fits.drawsFull, fits.drawsEmpty) @?= (0, 0, 0)
          none <- counted small [uint 8 1]
          (none.drawsInjected, none.drawsMissedFit) @?= (0, none.drawsUpdated + none.drawsFresh)
          full <- counted StoredPool { updated = [1 .. 160], fresh = [1001 .. 1040] } [uint 256 1]
          full.drawsFull @?= full.drawsInjected
          nothing <- counted emptyStoredPool [uint 256 1]
          nothing @?= mempty { drawsEmpty = 400 }
      , testCase "what a worker counted before a crash stays" $ do
          let before = initialWorkerState { storedStats = Just mempty { writesNew = 3, extremaBudgetHits = 1 } } :: WorkerState
              after = initialWorkerState { storedStats = Just mempty { writesNew = 4, drawsFresh = 2 } } :: WorkerState
          (withEarlier 10 before after).storedStats @?= Just mempty { writesNew = 7, extremaBudgetHits = 1, drawsFresh = 2 }
          (withEarlier 10 before $ withoutCounts after).storedStats @?= before.storedStats
          (withEarlier 10 initialWorkerState initialWorkerState).storedStats @?= Nothing
      ]

  , testGroup "Where a remembered value goes"
      [ testCase "the same places, by the same dice, as in version 5.0" $
          forM_ [ (pool, arguments) | pool <- pools, arguments <- handlers ] $ \(pool, arguments) ->
            forM_ [ (active, seed) | active <- [False, True], seed <- [1 .. 100] ] $ \(active, seed) ->
              -- with the number that is next, so none was drawn more or less
              drawn seed ((,) <$> injected 0.5 active pool arguments <*> getRandom)
                @?= (drawn seed ((,) <$> (txOf <$> version50 0.5 active pool arguments) <*> getRandom) :: (Tx, Int))
      , testCase "one number with room for it, before any array" $
          forM_ [1 .. 50] $ \seed -> do
            let goes pool arguments wanted = drawn seed (injected always False pool arguments) @?= txOf wanted
            goes [42] [uint 256 0] [uint 256 42]
            goes [300] [uint 8 1, uint 256 2, AbiBool True] [uint 8 1, uint 256 300, AbiBool True]
            goes [42] [uint 256 0, fixed [1, 2]] [uint 256 42, fixed [1, 2]]
            goes [42] [AbiBool True, fixed [1]] [AbiBool True, fixed [42]]
      , testCase "no struct, no array with a length of its own or of more than 8, and nothing without room" $
          forM_ [1 .. 50] $ \seed ->
            forM_ [[tuple [uint 256 1]], [dynamic [1, 2]], [fixed [1 .. 9]], [uint 8 1], [AbiBool True], []] $ \arguments ->
              drawn seed (injected always False [300] arguments) @?= txOf arguments
      , testCase "nothing when nothing is remembered or the kind does without" $
          forM_ [1 .. 50] $ \seed -> do
            drawn seed (injected always True [] [uint 256 1]) @?= txOf [uint 256 1]
            drawn seed (injected 0 True [42] [uint 256 1]) @?= txOf [uint 256 1]
      ]

  , testGroup "Into structs, with stored.inStructs"
      [ testCase "a field of a struct, also of one inside an array or another struct" $
          forM_ [1 .. 50] $ \seed -> do
            let goes arguments wanted = drawn seed (injectStoredValue True 300 arguments) @?= Just wanted
            goes [tuple [uint 256 1]] [tuple [uint 256 300]]
            goes [AbiBool True, tuple [uint 8 1, uint 256 2]] [AbiBool True, tuple [uint 8 1, uint 256 300]]
            goes [tuple [uint 8 1, tuple [AbiBool True, uint 128 2]]] [tuple [uint 8 1, tuple [AbiBool True, uint 128 300]]]
            goes [tuple [fixed [1]]] [tuple [fixed [300]]]
            goes [tuple [dynamic [1]]] [tuple [dynamic [300]]]
            goes [tuple [tuple [], dynamic [], uint 256 1]] [tuple [tuple [], dynamic [], uint 256 300]]
            goes [orders [[1]]] [orders [[300]]]
      , testCase "through the worker too" $
          forM_ [1 .. 50] $ \seed ->
            drawn seed (injectedBy (\rules -> rules { storedInStructs = True }) always False [42] [tuple [uint 256 1]]) @?= txOf [tuple [uint 256 42]]
      , testCase "a number that is too small for the value stays" $
          forM_ [1 .. 50] $ \seed -> do
            forM_ [[tuple [uint 8 1, uint 8 2]], [tuple [tuple [uint 8 1]], uint 8 2], [tuple []], [dynamic []], [AbiBool True], []] $ \arguments ->
              assertBool (show arguments) $ isNothing $ drawn seed $ injectStoredValue True 256 arguments
            drawn seed (injectStoredValue True 255 [tuple [uint 8 1]]) @?= Just [tuple [uint 8 255]]
      , testCase "a struct counts as much as one number beside it" $ do
          let made = many 1000 $ injectStoredValue True 300 [uint 256 1, tuple $ uint 256 <$> [1 .. 5]]
          length [ () | Just [AbiUInt _ 300, _] <- made ] `isBetween` (430, 570)
          -- and so does a struct inside it
          let inner = many 1000 $ injectStoredValue True 300 [tuple [uint 256 1, tuple $ uint 256 <$> [1 .. 5]]]
          length [ () | Just [AbiTuple vs] <- inner, V.take 1 vs == V.fromList [uint 256 300] ] `isBetween` (430, 570)
      , testCase "a number beside arrays gets it by the same dice as before" $
          forM_ [ arguments | arguments <- handlers, not $ any isStruct arguments, or [ size > 8 | AbiUInt size _ <- arguments ] ] $ \arguments ->
            forM_ [1 .. 100] $ \seed ->
              drawn seed ((,) <$> injectStoredValue True 300 arguments <*> getRandom)
                @?= (drawn seed ((,) <$> injectStoredValue False 300 arguments <*> getRandom) :: (Maybe [AbiValue], Int))
      , testCase "an array only when no number and no struct has room" $
          forM_ [1 .. 50] $ \seed -> do
            let goes arguments = drawn seed (injectStoredValue True 300 arguments)
            goes [uint 256 1, fixed [1, 2], dynamic [1, 2], orders [[1]]] @?= Just [uint 256 300, fixed [1, 2], dynamic [1, 2], orders [[1]]]
            goes [tuple [uint 256 1], dynamic [1]] @?= Just [tuple [uint 256 300], dynamic [1]]
            goes [uint 8 1, tuple [uint 8 1], dynamic [1]] @?= Just [uint 8 1, tuple [uint 8 1], dynamic [300]]
            goes [uint 8 1, fixed [1]] @?= Just [uint 8 1, fixed [300]]
            assertBool "a long array" $ isNothing $ goes [dynamic [1 .. 9], fixed [1 .. 9]]
      , testCase "no deeper, no wider and no more values than the limits" $
          forM_ [1 .. 50] $ \seed -> do
            let found arguments = isJust $ drawn seed $ injectStoredValue True 300 arguments
                nested n = iterate (\v -> tuple [v]) (uint 256 1) !! n
                bools n = replicate n $ AbiBool True
                -- 1 + 32 * (1 + 8) values
                many' = tuple $ replicate 32 $ AbiArray 8 AbiBoolType $ V.fromList $ bools 8
            found [nested maxStoredDepth] @?= True
            found [nested (maxStoredDepth + 1)] @?= False
            found [tuple $ bools 31 <> [uint 256 1]] @?= True
            found [tuple $ bools 32 <> [uint 256 1]] @?= False
            found [tuple [uint 256 1, many']] @?= True
            found [tuple [many', uint 256 1]] @?= False
            -- but the next argument has its chance
            found [many', uint 256 1] @?= True
            case drawn seed $ injectStoredValue True 300 [tuple [dynamic [1 .. 9]]] of
              Just [AbiTuple vs] | [AbiArrayDynamic _ ns] <- V.toList vs -> ns V.! 8 @?= uint 256 9
              other -> assertFailure $ show other
      , testProperty "one number with room changes, and no type" $
          forAll (chooseInt (0, 3) >>= \n -> vectorOf n (typeOf 3 >>= valueOf)) $ \arguments ->
            forAll (chooseInt (1, 1000000)) $ \seed ->
              case drawn seed $ injectStoredValue True 300 arguments of
                Nothing -> counterexample "there was room" $ any (hasRoom 300) arguments === False
                Just changed -> conjoin
                  [ map abiValueType changed === map abiValueType arguments
                  , [ (size, new) | (AbiUInt _ old, AbiUInt size new) <- zip (concatMap leaves arguments) (concatMap leaves changed), old /= new ]
                      `elem'` [[(128, 300)], [(256, 300)]]
                  ]
      ]

  , testGroup "Settings"
      [ testCase "both rules are off by default" $ do
          defaultConfig.campaignConf.stored @?= StoredConf { inStructs = False, byWriteKind = False }
          defaultStoredConf @?= defaultConfig.campaignConf.stored
      , testCase "each has a name of its own in the config" $ do
          forM_ [ ("stored: {}", (False, False)), ("stored: null", (False, False)), ("stored: {inStructs: true}", (True, False))
                , ("stored: {byWriteKind: true}", (False, True)), ("stored: {inStructs: true, byWriteKind: true}", (True, True)) ] $ \(yaml, (inStructs, byWriteKind)) ->
            case Y.decodeEither' yaml of
              Right (conf :: EConfig) -> conf.campaignConf.stored @?= StoredConf { inStructs, byWriteKind }
              Left e -> assertFailure $ show e
          forM_ ["stored: {inStruct: true}", "stored: true", "stored: {inStructs: 1}"] $ \yaml ->
            assertBool (show yaml) $ isLeft (Y.decodeEither' (yaml :: ByteString) :: Either Y.ParseException EConfig)
      , testCase "only workers of deep kinds go by them" $
          forM_ [minBound .. maxBound] $ \kind -> do
            let rulesWith stored = rulesFor (defaultConfig.campaignConf { stored } :: CampaignConf) kind
                off = rulesWith defaultStoredConf
                on = rulesWith StoredConf { inStructs = True, byWriteKind = True }
            (off.storedInStructs, off.storedByWriteKind) @?= (False, False)
            on @?= if isDeep kind then off { storedInStructs = True, storedByWriteKind = True } else off
            isDeep kind @?= kind `elem` [EchidnaDeep, MedusishDeep]
      ]

  , testGroup "Shrinking"
      [ testCase "each element of an array of a fixed length by its own coin" $ do
          let shrunk = [ V.toList vs | AbiArray _ _ vs <- many 1000 $ shrinkAbiValue $ fixed [big, big] ]
          length shrunk @?= 1000
          length (filter staysAlone shrunk) `isBetween` (200, 300)
          length (filter (== [uint 256 big, uint 256 big]) shrunk) `isBetween` (200, 300)
      , testCase "and of one without" $ do
          let shrunk = [ V.toList vs | AbiArrayDynamic _ vs <- many 4000 $ shrinkAbiValue $ dynamic [big, big] ]
          length shrunk @?= 4000
          -- in one of ten tries elements change, in the others they go
          length (filter staysAlone shrunk) `isBetween` (60, 140)
      ]
  ]
  where
  big = 10 ^ (30 :: Int) :: Integer
  staysAlone = \case
    [a, b] -> a == uint 256 big && b /= a
    _ -> False
  sizes (pool :: StoredPool) = (length pool.updated, length pool.fresh)
  ended ((slots, total), hit) = (Map.toList slots, total, hit)
  isStruct = \case AbiTuple _ -> True; _ -> False
  given `elem'` wanted = counterexample (show given) $ given `elem` wanted

-- | More than any number that 'getRandom' gives, so every new call gets a value.
always :: Double
always = 2

drawn :: Int -> Rand StdGen a -> a
drawn seed action = evalRand action (mkStdGen seed)

many :: Int -> Rand StdGen a -> [a]
many n = drawn 1 . replicateM n

isBetween :: Int -> (Int, Int) -> IO ()
isBetween n (low, high) = assertBool (show n <> " is not between " <> show low <> " and " <> show high) $ n >= low && n <= high

uint :: Int -> Integer -> AbiValue
uint size = AbiUInt size . fromInteger

fixed, dynamic :: [Integer] -> AbiValue
fixed ns = AbiArray (length ns) (AbiUIntType 256) $ V.fromList $ uint 256 <$> ns
dynamic ns = AbiArrayDynamic (AbiUIntType 256) $ V.fromList $ uint 256 <$> ns

tuple :: [AbiValue] -> AbiValue
tuple = AbiTuple . V.fromList

-- | An array of structs with these numbers
orders :: [[Integer]] -> AbiValue
orders = \case
  [] -> AbiArrayDynamic (AbiTupleType mempty) mempty
  order : others -> AbiArrayDynamic (abiValueType $ struct order) $ V.fromList $ struct <$> order : others
  where struct = tuple . map (uint 256)

-- | All values that are no struct and no array, in order
leaves :: AbiValue -> [AbiValue]
leaves = \case
  AbiTuple vs -> concatMap leaves vs
  AbiArray _ _ vs -> concatMap leaves vs
  AbiArrayDynamic _ vs -> concatMap leaves vs
  value -> [value]

-- | Whether a number in it has room, without the limits of 'injectStoredValue'
hasRoom :: Integer -> AbiValue -> Bool
hasRoom n value = or [ n < 2 ^ size | AbiUInt size _ <- leaves value ]

-- | So small that no limit of 'injectStoredValue' is met
typeOf :: Int -> Gen AbiType
typeOf depth = oneof $ simple : [ inside | depth > 0, inside <- [fixedOf, dynamicOf, structOf] ]
  where
  simple = elements [AbiUIntType 8, AbiUIntType 128, AbiUIntType 256, AbiBoolType]
  fixedOf = AbiArrayType <$> chooseInt (1, 3) <*> typeOf (depth - 1)
  dynamicOf = AbiArrayDynamicType <$> typeOf (depth - 1)
  structOf = chooseInt (0, 3) >>= \n -> AbiTupleType . V.fromList <$> vectorOf n (typeOf (depth - 1))

valueOf :: AbiType -> Gen AbiValue
valueOf = \case
  AbiUIntType size -> uint size . toInteger <$> chooseInt (0, 255)
  AbiArrayType n t -> AbiArray n t . V.fromList <$> vectorOf n (valueOf t)
  AbiArrayDynamicType t -> chooseInt (0, 3) >>= \n -> AbiArrayDynamic t . V.fromList <$> vectorOf n (valueOf t)
  AbiTupleType ts -> AbiTuple <$> traverse valueOf ts
  _ -> AbiBool <$> elements [False, True]

txOf :: [AbiValue] -> Tx
txOf arguments = basicTx "f" arguments 0x10000 0x20000 1000000 (0, 0)

-- | The values after a call that wrote these, without @stored.byWriteKind@
rememberStored :: [W256] -> [W256] -> [W256]
rememberStored wrote before = pool.updated
  where pool = noteStoredPool False maxStored ((0,) <$> wrote) StoredPool { updated = before, fresh = [] }

-- | What 'noteStoredPool' has to give, written with a new set for each comparison. Kept here to
-- compare with. Do not change it.
plainStoredPool :: Bool -> Int -> [(W256, W256)] -> StoredPool -> StoredPool
plainStoredPool byWriteKind cap writes pool
  | null wrote = pool
  | not byWriteKind =
      let new = distinct (take cap (snd <$> wrote))
      in StoredPool { updated = take cap $ new <> (pool.updated `without` new), fresh = [] }
  | otherwise =
      let newUpdated = distinct [ new | (old, new) <- wrote, old /= 0 ]
          newFresh = distinct [ new | (old, new) <- wrote, old == 0 ]
          allUpdated = newUpdated <> (pool.updated `without` newUpdated)
          allFresh = newFresh <> (pool.fresh `without` newFresh)
          uGuar = (cap * 4) `div` 5
          uTake = take cap allUpdated
          freshUnique = allFresh `without` take uGuar uTake
          updated = take (max uGuar (cap - length freshUnique)) uTake
          fresh = take (cap - length updated) $ allFresh `without` updated
      in StoredPool { updated, fresh }
  where
  wrote = filter ((/= 0) . snd) writes
  distinct = go 0 Set.empty
    where
    go _ _ [] = []
    go n seen (x : xs)
      | n >= cap = []
      | x `Set.member` seen = go n seen xs
      | otherwise = x : go (n + 1) (Set.insert x seen) xs
  values `without` others = let known = Set.fromList others in filter (`Set.notMember` known) values

-- | 'bitBucket' in version 5.0, kept here to compare with. Do not change it.
bitBucket50 :: W256 -> Int
bitBucket50 0 = 0
bitBucket50 w = go (toInteger w) 0 128
  where
  go :: Integer -> Int -> Int -> Int
  go x acc 0 = acc + if x > 0 then 1 else 0
  go x acc step =
    let shifted = x `div` (2 ^ step)
    in if shifted > 0 then go shifted (acc + step) (step `div` 2) else go x acc (step `div` 2)

-- | A new call of a worker with this share of 'storedShare', with and without
-- @activeContracts@, that remembers these values.
injected :: Double -> Bool -> [W256] -> [AbiValue] -> Rand StdGen Tx
injected = injectedBy id

-- | The same with a change of the rules
injectedBy :: (Rules -> Rules) -> Double -> Bool -> [W256] -> [AbiValue] -> Rand StdGen Tx
injectedBy change storedShare activeContracts values arguments = evalStateT (withStoredValue $ txOf arguments) worker
  where
  worker = before { rules = change before.rules, storedValues = StoredPool { updated = values, fresh = [] } } :: WorkerState
  before = deepWorker storedShare activeContracts

deepWorker :: Double -> Bool -> WorkerState
deepWorker storedShare activeContracts = initialWorkerState { rules, genDict }
  where
  rules = (rulesOf EchidnaDeep) { storedShare } :: Rules
  genDict = emptyDict { activeContracts } :: GenDict

-- | The account of the cheatcodes, which is no part of a protocol
cheats :: Addr
cheats = forceAddr cheatCode

-- | The writes of a call, to few slots: contract, slot, value before, value after
writesOf :: Gen [(Addr, W256, W256, W256)]
writesOf = listOf $ (,,,) <$> elements [1, 2, cheats] <*> (fromIntegral <$> chooseInt (1, 5)) <*> value <*> value
  where value = oneof [pure 0, (2 ^) <$> chooseInt (0, 255), fromIntegral <$> chooseInt (1, 1000)]

-- | What 'Echidna.Execution.checkStorageExtrema' did in version 5.0, kept here to compare
-- with. Do not change it. Only the check at the start is new: with the budget spent it took in
-- slots that could not matter any more.
extrema50 :: Int -> Int -> Int -> CoreSlotExtrema -> [(Addr, W256, W256, W256)] -> (CoreSlotExtrema, Bool)
extrema50 maxSlots maxPerSlot maxTotal (smap, tot) writes
  | tot >= maxTotal = ((smap, tot), False)
  | otherwise = ((smap', tot'), foundAny)
  where
  clean = [ (a, k, bitBucket v) | (a, k, _, v) <- writes, a /= forceAddr cheatCode ]
  (tot', smap', foundAny) = foldl' step (tot, smap, False) clean
  step :: (Int, Map (Addr, W256) (Int, Int, Int), Bool) -> (Addr, W256, Int) -> (Int, Map (Addr, W256) (Int, Int, Int), Bool)
  step (t, m, found) (a, k, b) = case Map.lookup (a, k) m of
    Nothing
      | Map.size m < maxSlots -> (t, Map.insert (a, k) (b, b, 0) m, found)
      | otherwise -> (t, m, found)
    Just (lo, hi, cnt)
      | t < maxTotal && cnt < maxPerSlot && (b < lo || b > hi) -> (t + 1, Map.insert (a, k) (min lo b, max hi b, cnt + 1) m, True)
      | otherwise -> (t, m, found)

-- | Around the 50 values that are drawn more often, and around the limit
pools :: [[W256]]
pools = [[], [7], [300, 7], take 50 mixed, take 51 mixed, take 200 mixed]
  where mixed = [ if even n then n else 2 ^ (200 :: Int) + n | n <- [1 .. 200] ]

handlers :: [[AbiValue]]
handlers =
  [ [], [uint 256 1], [uint 8 1], [uint 8 1, uint 128 2, uint 256 3], [AbiBool True, uint 256 1]
  , [uint 256 1, fixed [1, 2]], [uint 8 1, fixed [1, 2]], [fixed [1, 2], fixed [1, 2, 3]], [fixed [1 .. 9]]
  , [tuple [uint 256 1, uint 256 2]], [dynamic [1, 2]], [uint 256 1, tuple [uint 256 2], dynamic [3]]
  ]

-- | What 'withStoredValue' did with the arguments of a new call in version 5.0, kept here to
-- compare with. Do not change it.
version50 :: MonadRandom m => Double -> Bool -> [W256] -> [AbiValue] -> m [AbiValue]
version50 share activeOn values arguments
  | not (share > 0) || null values = pure arguments
  | otherwise = do
      now <- (< share) <$> getRandom
      if not now then pure arguments else do
        let n = length values
        poolLen <- if n > 50 then (\recent -> if recent then 50 else n) <$> getRandom else pure n
        v1 <- (values !!) <$> getRandomR (0, poolLen - 1)
        value <- if activeOn && poolLen >= 2
          then getRandomR (0 :: Int, 9) >>= \case
            0 -> do
              v2 <- (values !!) <$> getRandomR (0, poolLen - 1)
              let tot = toInteger v1 + toInteger v2
              pure $ if tot < 2 ^ (256 :: Int) then fromInteger tot else v1
            1 -> do
              v2 <- (values !!) <$> getRandomR (0, poolLen - 1)
              pure $ if v1 >= v2 then v1 - v2 else v2 - v1
            _ -> pure v1
          else pure v1
        let places = [ (place, size) | (place, AbiUInt size _) <- zip [0 ..] arguments, size == 256 || value < 2 ^ size ]
        if not (null places) then do
          (place, size) <- (places !!) <$> getRandomR (0, length places - 1)
          pure [ if at == place then AbiUInt size (fromIntegral value) else argument | (at, argument) <- zip [0 :: Int ..] arguments ]
        else do
          let arrPlaces =
                [ (place, idx, size)
                | (place, AbiArray len _ vs) <- zip [0 ..] arguments
                , len <= 8
                , (idx, AbiUInt size _) <- zip [0 ..] (V.toList vs)
                , size == 256 || value < 2 ^ size
                ]
          if null arrPlaces then pure arguments else do
            (place, idx, size) <- (arrPlaces !!) <$> getRandomR (0, length arrPlaces - 1)
            let upd (at, AbiArray len ty vs) | at == place =
                  AbiArray len ty (vs V.// [(idx, AbiUInt size (fromIntegral value))])
                upd (_, arg) = arg
            pure $ map upd (zip [0 :: Int ..] arguments)
