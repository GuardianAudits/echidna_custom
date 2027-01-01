-- | The numbers that workers of deep kinds remember from the storage, and where they put
-- them, see 'Echidna.Execution.withStoredValue'.
module Tests.StoredNumbers (storedNumbersTests) where

import Control.Monad (forM_, replicateM)
import Control.Monad.Random.Strict (MonadRandom, Rand, StdGen, evalRand, getRandom, getRandomR, mkStdGen)
import Control.Monad.State.Strict (evalStateT)
import Data.ByteString (ByteString)
import Data.Either (isLeft)
import Data.Maybe (isJust, isNothing)
import Data.Vector qualified as V
import Data.Yaml qualified as Y
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))
import Test.Tasty.QuickCheck (Gen, chooseInt, conjoin, counterexample, elements, forAll, oneof, testProperty, vectorOf, (===))

import EVM.ABI (AbiType(..), AbiValue(..), abiValueType)
import EVM.Types (W256)

import Echidna.ABI (GenDict(..), emptyDict, shrinkAbiValue)
import Echidna.Config (defaultConfig)
import Echidna.Execution (injectStoredValue, maxStoredDepth, rememberStored, withStoredValue)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), initialWorkerState, rulesFor)
import Echidna.Types.Config (EConfig(..))
import Echidna.Types.Core (CoreKind(..), Rules(..), isDeep, rulesOf)
import Echidna.Types.Stored (StoredConf(..), defaultStoredConf)
import Echidna.Types.Tx (Tx, basicTx)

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

-- | A new call of a worker with this share of 'storedShare', with and without
-- @activeContracts@, that remembers these values.
injected :: Double -> Bool -> [W256] -> [AbiValue] -> Rand StdGen Tx
injected = injectedBy id

-- | The same with a change of the rules
injectedBy :: (Rules -> Rules) -> Double -> Bool -> [W256] -> [AbiValue] -> Rand StdGen Tx
injectedBy change storedShare activeContracts storedValues arguments = evalStateT (withStoredValue $ txOf arguments) worker
  where
  worker = initialWorkerState { rules, genDict, storedValues } :: WorkerState
  rules = change (rulesOf EchidnaDeep) { storedShare } :: Rules
  genDict = emptyDict { activeContracts } :: GenDict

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
