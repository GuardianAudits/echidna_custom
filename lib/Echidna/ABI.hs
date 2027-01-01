{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
module Echidna.ABI where

import Control.Monad (liftM2, liftM3, foldM, replicateM, zipWithM)
import Control.Monad.Random.Strict (MonadRandom, join, getRandom, getRandoms, getRandomR, uniform, fromList)
import Control.Monad.Random.Strict qualified as Random
import Data.Binary.Put (runPut, putWord32be)
import Data.BinaryWord (unsignedWord)
import Data.Bits (bit)
import Data.Bool (bool)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy as BSLazy (toStrict)
import Data.DoubleWord (Int256, Word256)
import Data.Foldable (toList)
import Data.List (intercalate, nub)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, catMaybes, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Encoding qualified as TE
import Data.Vector (Vector)
import Data.Vector qualified as V
import Data.Word (Word8)
import Numeric (showHex)

import EVM.ABI hiding (genAbiValue)
import EVM.Types (Addr, abiKeccak, W256, FunctionSelector(..))

import Echidna.Mutator.Array (mutateLL, replaceAt)
import Echidna.Types.Core (ValueRule(..))
import Echidna.Types.Core qualified as Core
import Echidna.Types.Random
import Echidna.Types.Signature

-- | Fallback function is the null string
fallback :: SolSignature
fallback = ("",[])

commonTypeSizes :: [Int]
commonTypeSizes = [8,16..256]

mkValidAbiInt :: Int -> Int256 -> Maybe AbiValue
mkValidAbiInt i x =
  if unsignedWord (abs x) < bit (i - 1)
     then Just $ AbiInt i x
     else Nothing

mkValidAbiUInt :: Int -> Word256 -> Maybe AbiValue
mkValidAbiUInt 256 x = Just $ AbiUInt 256 x
mkValidAbiUInt i x = if x < bit i then Just $ AbiUInt i x else Nothing

makeNumAbiValues :: Integer -> [AbiValue]
makeNumAbiValues i =
  let l f = f <$> commonTypeSizes <*> fmap fromIntegral ([i-3..i+3] ++ [(-i)-3 .. (-i)+3])
  in catMaybes (l mkValidAbiInt ++ l mkValidAbiUInt)

makeArrayAbiValues :: ByteString -> [AbiValue]
makeArrayAbiValues b =
  let size = BS.length b
  in [AbiString b, AbiBytesDynamic b] ++
     fmap (\n -> AbiBytes n . BS.append b $ BS.replicate (n - size) 0) [size..32]

-- | Pretty-print some 'AbiValue'.
ppAbiValue :: Map Addr Text -> AbiValue -> String
ppAbiValue labels = \case
  AbiUInt _ n         -> show n
  AbiInt  _ n         -> show n
  AbiAddress n        -> ppAddr labels n
  AbiBool b           -> if b then "true" else "false"
  AbiBytes _ b        -> show b
  AbiBytesDynamic b   -> show b
  AbiString s         -> show s
  AbiArrayDynamic _ v -> "[" <> commaSeparated v <> "]"
  AbiArray _ _ v      -> "[" <> commaSeparated v <> "]"
  AbiTuple v          -> "(" <> commaSeparated v <> ")"
  AbiFunction a sel   -> show a <> ":" <> show sel
  where
    commaSeparated v = intercalate ", " $ ppAbiValue labels <$> toList v

ppAddr :: Map Addr Text -> Addr -> String
ppAddr labels addr = "0x" <> showHex addr "" <> label
  where
    label = case Map.lookup addr labels of
      Nothing -> ""
      Just l -> " «" <> T.unpack l <> "»"

-- | Get the signature from a Solidity function.
signatureCall :: SolCall -> SolSignature
signatureCall (t, vs) = (t, map abiValueType vs)

-- | Get the text signature of a solidity method (for later hashing)
encodeSig :: SolSignature -> Text
encodeSig (n, ts) =
  n <> "(" <> T.intercalate "," (abiTypeSolidity <$> ts) <> ")"

-- | Get the text signature of a solidity method (for later hashing)
encodeSigWithName :: Text -> SolSignature -> Text
encodeSigWithName cn (n, ts) =
  last (T.split (==':') cn) <> "." <> n <> "(" <> T.intercalate "," (abiTypeSolidity <$> ts) <> ")"

-- | Get the signature of a solidity method
hashSig :: Text -> FunctionSelector
hashSig = abiKeccak . TE.encodeUtf8

-- | Configuration necessary for generating new 'SolCall's. Don't construct this
-- by hand! Use 'mkGenDict'.
data GenDict = GenDict
  { pSynthA    :: Float
    -- ^ Fraction of time to use dictionary vs. synthesize
  , pKnownAddress :: Float
    -- ^ The same for addresses, see 'Echidna.Types.Core.addressShare'
  , constants  :: !(Map AbiType (Set AbiValue))
    -- ^ Constants to use, sorted by type: those of the source and learned ones
  , sourceConstants :: !(Map AbiType (Set AbiValue))
    -- ^ The ones that are never forgotten
  , recent     :: !(Map AbiType (Set AbiValue))
    -- ^ Learned since the type was last cleared out, see 'learnValues'
  , inputTypes :: !(Set AbiType)
    -- ^ Types a value can be needed for; others are not learned
  , wholeCalls :: !(Map SolSignature (Set SolCall))
    -- ^ Whole calls to use, sorted by type
  , defSeed    :: Int
    -- ^ Default seed to use if one is not provided in EConfig
  , rTypes     :: Text -> Maybe AbiType
    -- ^ Return types of any methods we scrape return values from
  , dictValues :: !(Set W256)
    -- ^ A set of int/uint constants for better performance
  , callbackSigs    :: ![SolSignature]
    -- ^ A list of callback signatures (for generating random callbacks)
  , valueRule  :: !ValueRule
    -- ^ How values are made: with 'MedusaValues' see 'medusaValue'
  , arithmetic :: !Bool
    -- ^ Whether 'MedusaValues' may change an integer by a step of arithmetic
  , integers   :: !(Set Integer)
    -- ^ With 'MedusaValues' the integers to use, in place of 'dictValues'. They
    -- keep their sign: a division by -7 is not one by the word of -7
  , medusaStart :: MedusaStart
    -- ^ What is in the dictionary at the start with 'MedusaValues', in place of
    -- 'sourceConstants'. Only read when a worker needs it: it can take all sources
  , knownAddresses :: !Bool
    -- ^ With 'MedusaValues': three of four addresses are ones that the run knows, the
    -- others one of 'pregenAdds', and numbers of the sources are no addresses
  , fairCorpus :: !Bool
    -- ^ Merge wholeCalls per signature up to a cap, and bound learned dictionary entries per type
  , activeContracts :: !Bool
    -- ^ Prioritize recently storage-active contracts for address args and add log-scale uints
  , activeAddrs :: ![AbiValue]
    -- ^ Small LRU list of contracts whose storage was recently modified
  , smallSteps :: !Bool
    -- ^ Whether half of the changed numbers move by a little only, see 'mutateNum'
  }

data MedusaStart = MedusaStart
  { integers :: Set Integer
  , others   :: Set AbiValue
  } deriving (Eq, Show)

instance Semigroup MedusaStart where
  a <> b = MedusaStart (a.integers <> b.integers) (a.others <> b.others)

hashMapBy
  :: (Ord k, Eq k, Ord a)
  => (a -> k)
  -> Set a
  -> Map k (Set a)
hashMapBy f = Map.fromListWith Set.union . fmap (\v -> (f v, Set.singleton v)) . Set.toList

maxWholeCalls :: Int
maxWholeCalls = 64

gaddCalls :: Set SolCall -> GenDict -> GenDict
gaddCalls calls dict
  | dict.fairCorpus || dict.activeContracts = dict { wholeCalls = Map.unionWith merge dict.wholeCalls added }
  | otherwise = dict { wholeCalls = dict.wholeCalls <> added }
  where
    added = hashMapBy (fmap $ fmap abiValueType) calls
    merge old new = if Set.size old >= maxWholeCalls then old else Set.union old new

-- | Construct a 'GenDict' from some dictionaries, a 'Float', a default seed,
-- and a typing rule for return values
mkGenDict
  :: Float        -- ^ Percentage of time to mutate instead of synthesize. Should be in [0,1]
  -> Set AbiValue -- ^ A list of 'AbiValue' constants to use during dictionary-based generation
  -> Set SolCall  -- ^ A list of complete 'SolCall's to mutate
  -> Int          -- ^ A default seed
  -> (Text -> Maybe AbiType) -- ^ A return value typing rule
  -> [SolSignature] -- ^ Functions that can be called back
  -> [SolSignature] -- ^ Functions that are fuzzed
  -> GenDict
mkGenDict mutationChance abiValues solCalls seed typingRule callbacks fuzzed = GenDict
  { pSynthA = mutationChance
  , pKnownAddress = mutationChance
  , constants = known
  , sourceConstants = known
  , recent = Map.empty
  , inputTypes = neededTypes callbacks fuzzed
  , wholeCalls = hashMapBy (fmap $ fmap abiValueType) solCalls
  , defSeed = seed
  , rTypes = typingRule
  , dictValues = mkDictValues abiValues
  , callbackSigs = callbacks
  , valueRule = EchidnaValues
  , arithmetic = False
  , integers = Set.empty
  , medusaStart = MedusaStart Set.empty Set.empty
  , knownAddresses = False
  , fairCorpus = False
  , activeContracts = False
  , activeAddrs = []
  , smallSteps = False
  }
  where known = hashMapBy abiValueType abiValues

emptyDict :: GenDict
emptyDict = mkGenDict 0 Set.empty Set.empty 0 (const Nothing) [] []

-- | The types of all arguments and of their parts. A dynamic byte array can
-- be the call of a callback, which has arguments too.
neededTypes :: [SolSignature] -> [SolSignature] -> Set AbiType
neededTypes callbacks fuzzed
  | AbiBytesDynamicType `Set.member` direct = direct <> typesOf callbacks
  | otherwise = direct
  where
    direct = typesOf fuzzed
    typesOf = Set.fromList . concatMap (concatMap parts . snd)
    parts t = t : case t of
      AbiArrayDynamicType t' -> parts t'
      AbiArrayType _ t'      -> parts t'
      AbiTupleType ts        -> concatMap parts ts
      _                      -> []

-- | The dictionary with these addresses and those that were known at the start, and no others.
withAddresses :: Set AbiValue -> GenDict -> GenDict
withAddresses addresses dict = dict { constants = Map.insert AbiAddressType (addresses <> atStart) dict.constants }
  where atStart = Map.findWithDefault Set.empty AbiAddressType dict.sourceConstants

maxActiveAddrs :: Int
maxActiveAddrs = 16

-- | Prepend recently storage-active contract addresses to the small LRU list.
-- | Strictly evaluate spine and address payloads so activeAddrs never accumulates thunks.
forceActiveAddrs :: [AbiValue] -> [AbiValue]
forceActiveAddrs = go
  where
    go [] = []
    go (x : xs) =
      let !xs' = go xs
      in case x of
           AbiAddress a -> let !_ = a == 0 in x : xs'
           _            -> x `seq` (x : xs')

noteActiveAddrs :: [AbiValue] -> GenDict -> GenDict
noteActiveAddrs [] dict = dict
noteActiveAddrs addrs dict =
  let !updated = forceActiveAddrs $ take maxActiveAddrs $ fresh <> filter (`notElem` fresh) dict.activeAddrs
  in dict { activeAddrs = updated }
  where fresh = nub addrs

-- | Log-scale (bit-length uniform) unsigned integer in [0, 2^n - 1].
getRandomUintLog :: MonadRandom m => Int -> m Integer
getRandomUintLog n | n <= 0 = pure 0
                   | otherwise = do
                       narrow <- getRandom :: MonadRandom m => m Bool
                       let hi = if narrow then min 64 n else n
                       k <- getRandomR (1, hi)
                       getRandomR (0, (2 ^ k) - 1)

-- | Pick an address favoring recently storage-active contracts when enabled.
genActiveAddress :: MonadRandom m => GenDict -> m AbiValue
genActiveAddress dict = do
  r <- getRandom :: MonadRandom m => m Float
  let pActive = min 0.55 (0.08 * fromIntegral (length dict.activeAddrs))
  if r < pActive && not (null dict.activeAddrs)
    then rElem $ NE.fromList dict.activeAddrs
    else if r < 0.95
      then case Map.lookup AbiAddressType dict.constants of
        Just known | not (null known) -> rElem' known
        _ -> rElem $ NE.fromList pregenAbiAdds
      else rElem $ NE.fromList pregenAbiAdds

-- | Add values from return data and events, which have to be evaluated already.
-- A type with more than 'maxRecent' new values forgets the ones before them,
-- so a long campaign keeps between one and two times that many, the latest.
learnValues :: Map AbiType (Set AbiValue) -> GenDict -> GenDict
learnValues found dict
  | Map.null full = dict
      { constants = Map.unionWith Set.union dict.constants useful
      , recent = recent
      , dictValues = Set.union (numbers found) dict.dictValues
      , integers = withIntegers found dict.integers
      }
  | otherwise = dict
      { constants = constants
      , recent = rest
      , dictValues = numbers constants
      , integers = withIntegers constants (startIntegers dict)
      }
  where
    withIntegers values known = case dict.valueRule of
      EchidnaValues -> dict.integers
      MedusaValues -> known <> signedNumbers values
    useful = Map.filterWithKey (\t _ -> isUseful dict t) found
    recent = Map.unionWith Set.union dict.recent useful
    limit = if dict.fairCorpus || dict.activeContracts then maxRecentFair else maxRecent
    (full, rest) = Map.partition ((> limit) . Set.size) recent
    source = Map.intersection dict.sourceConstants full
    constants = Map.unionWith Set.union source full
      <> Map.unionWith Set.union dict.constants useful

-- | All integers of a dictionary.
numbers :: Map AbiType (Set AbiValue) -> Set W256
numbers = mkDictValues . Set.unions . Map.elems . Map.filterWithKey (\t _ -> isNumber t)

-- | The same as numbers that can be negative.
signedNumbers :: Map AbiType (Set AbiValue) -> Set Integer
signedNumbers values = Set.fromList $ mapMaybe signed $ concatMap Set.toList values
  where
  signed = \case
    AbiUInt _ n -> Just $ toInteger n
    AbiInt _ n  -> Just $ toInteger n
    _           -> Nothing

-- | Whether values of a type are worth learning. Numbers always are: of any
-- size they serve as delays and as the ether of a call.
isUseful :: GenDict -> AbiType -> Bool
isUseful dict t = isNumber t || t `Set.member` dict.inputTypes

isNumber :: AbiType -> Bool
isNumber = \case
  AbiUIntType _ -> True
  AbiIntType _  -> True
  _             -> False

maxRecent :: Int
maxRecent = 20000

maxRecentFair :: Int
maxRecentFair = 128

mkDictValues :: Set AbiValue -> Set W256
mkDictValues =
  Set.foldl' (\acc e -> maybe acc (`Set.insert` acc) (fromValue e)) Set.empty
  where fromValue (AbiUInt _ n) = Just (fromIntegral n)
        fromValue (AbiInt  _ n) = Just (fromIntegral n)
        fromValue _             = Nothing

-- Generate a random integer using a pow scale:
getRandomPow :: (MonadRandom m) => Int -> m Integer
getRandomPow n = if n <= 0 then return 0 else
  do
   -- uniformly generate a number from 20 to n
   mexp <- getRandomR (20, n)
   -- uniformly generate a number from the range 2 ^ (mexp / 2) to 2 ^ mexp
   getRandomR (2 ^ (mexp `div` 2), 2 ^ mexp)

-- Generate a random unsigned integer with the following distribution:
-- * 9% (2/21) uniformly from 0 to 1024
-- * 76% (16/21) uniformly from 0 to 2 ^ n - 5
-- * 9% (2/21) uniformly from 2 ^ n - 5 to 2 ^ n - 1.
-- * 4% (1/21) using the getRandomPow function
getRandomUint :: MonadRandom m => Int -> m Integer
getRandomUint n =
  join $ Random.weighted
    [ (getRandomR (0, 1023), 2)
    , (getRandomR (0, 2 ^ n - 5), 16)
    , (getRandomR (2 ^ n - 5, 2 ^ n - 1), 2)
    , (getRandomPow (n - 5), 1)
    ]

-- | Generate a random signed integer with the following distribution:
-- * 10% uniformly from the range -1023 to 1023.
-- * 90% uniformly from the range -1 * 2 ^ (n - 1) to 2 ^ (n - 1) - 1.
getRandomInt :: MonadRandom m => Int -> m Integer
getRandomInt n =
  getRandomR =<< Random.weighted
    [ ((-1023, 1023), 1)
    , (((-1) * 2 ^ (n - 1), 2 ^ (n - 1) - 1), 9)
    ]

-- | Synthesize a random 'AbiValue' given its 'AbiType'. Doesn't use a dictionary.
-- Note that we define the dictionary case ('genAbiValueM') first (below), so
-- recursive types can be generated using the same dictionary easily
genAbiValue :: MonadRandom m => AbiType -> m AbiValue
genAbiValue = genAbiValueM emptyDict

-- Mutation helper functions

-- | Given an 'Integral' number n, get a random number in [0,2n]. With small steps
-- every second one is instead 1 to 2^k away from n, for a random k up to 32.
mutateNum :: (Integral a, MonadRandom m) => Bool -> a -> m a
mutateNum smallSteps x = do
  small <- if smallSteps then getRandom else pure False
  bool (x +) (x -) <$> getRandom <*> (fromIntegral <$> if small then littleBit else getRandomR (0, toInteger x))
  where
  littleBit = getRandomR (0, 32 :: Int) >>= \k -> getRandomR (1, 2 ^ k)

fixAbiUInt :: Int -> Word256 -> AbiValue
fixAbiUInt n x = AbiUInt n (x `mod` ((2 ^ n) - 1))

fixAbiInt :: Int -> Int256 -> AbiValue
fixAbiInt n x =
  if x <= -(2 ^ (n - 1))
     then AbiInt n (-(2 ^ n))
     else AbiInt n (x `mod` (2 ^ (n - 1) - 1))

-- | Given a way to generate random 'Word8's and a 'ByteString' b of length l,
-- generate between 0 and 2l 'Word8's and insert them into b at random indices.
addChars :: MonadRandom m => m Word8 -> ByteString -> m ByteString
addChars c b = foldM withR b . enumFromTo 0 =<< rand where
  rand       = getRandomR (0, BS.length b - 1)
  withR b' n = (\x -> BS.take n b' <> BS.singleton x <> BS.drop (n + 1) b') <$> c

-- | Like 'addChars', but instead of adding random chars, simply adding null bytes.
addNulls :: MonadRandom m => ByteString -> m ByteString
addNulls = addChars $ pure 0

-- | Given a \"list-y\" structure with analogs of 'take', 'drop', and 'length',
-- remove some elements at random.
shrinkWith
  :: MonadRandom m
  => (Int -> a -> a) -- ^ 'take' function
  -> (Int -> a -> a) -- ^ 'drop' function
  -> (a -> Int)      -- ^ 'length' function
  -> a               -- ^ Structure to shrink
  -> m a
shrinkWith f g l t =
  let rand = getRandomR (0, l t)
  in liftM2 (\x y -> f x $ g y t) rand rand

-- | Given a 'ByteString', remove some characters at random.
shrinkBS :: MonadRandom m => ByteString -> m ByteString
shrinkBS = shrinkWith BS.take BS.drop BS.length

-- | Given a 'Vector', remove some elements at random.
shrinkV :: MonadRandom m => Vector a -> m (Vector a)
shrinkV = shrinkWith V.take V.drop V.length

-- Mutation

-- | Check if an 'AbiValue' is as \"small\" (trivial) as possible (using ad-hoc heuristics).
canShrinkAbiValue :: AbiValue -> Bool
canShrinkAbiValue = \case
  AbiUInt _ 0         -> False
  AbiInt  _ 0         -> False
  AbiBool b           -> b
  AbiBytes _ b        -> BS.any (/= 0) b
  AbiBytesDynamic ""  -> False
  AbiString ""        -> False
  AbiArray _ _ l      -> any canShrinkAbiValue l
  AbiArrayDynamic _ l -> l /= mempty
  AbiTuple v          -> any canShrinkAbiValue v
  AbiAddress 0        -> False
  _                   -> True

shrinkInt :: (Integral a, MonadRandom m) => a -> m a
shrinkInt x = fromIntegral <$> getRandomR (0, toInteger x)

-- | Given an 'AbiValue', generate a random \"smaller\" (simpler) value of the same 'AbiType'.
shrinkAbiValue :: MonadRandom m => AbiValue -> m AbiValue
shrinkAbiValue = \case
  AbiUInt n m         -> AbiUInt n <$> shrinkInt m
  AbiInt n m          -> AbiInt n  <$> shrinkInt m
  AbiAddress 0        -> pure $ AbiAddress 0
  AbiAddress _        -> rElem' $ Set.fromList [AbiAddress 0, AbiAddress 0xdeadbeef]
  AbiBool _           -> pure $ AbiBool False
  AbiBytes n b        -> AbiBytes n <$> addNulls b
  AbiBytesDynamic b   -> fmap AbiBytesDynamic $ addNulls =<< shrinkBS b
  AbiString b         -> fmap AbiString       $ addNulls =<< shrinkBS b
  AbiArray n t l      -> AbiArray n t <$> traverse shrinkAbiValue' l
  AbiArrayDynamic t l -> getRandomR (0, 9 :: Int) >>=
    -- 10% of chance of shrinking elements
    \case 0 -> AbiArrayDynamic t <$> traverse shrinkAbiValue' l
          _ -> AbiArrayDynamic t <$> shrinkV l
  AbiTuple v          -> AbiTuple <$> traverse shrinkAbiValue' v
  AbiFunction a sel   -> pure $ AbiFunction a sel
  -- each part by a coin of its own, so that one that has to stay can while the others shrink
  where shrinkAbiValue' x = liftM3 bool (pure x) (shrinkAbiValue x) getRandom

-- | Given a 'SolCall', generate a random \"smaller\" (simpler) call.
shrinkAbiCall :: MonadRandom m => SolCall -> m SolCall
shrinkAbiCall (name, vals) = do
  let numShrinkable = length $ filter canShrinkAbiValue vals

  halfwayVal <- getRandomR (0, numShrinkable)
  -- This list was made arbitrarily. Feel free to change
  let numToShrinkOptions = [1, 2, halfwayVal, numShrinkable]

  numToShrink <- min numShrinkable <$> uniform numToShrinkOptions
  shrunkVals <- shrinkVals (fromIntegral numShrinkable) (fromIntegral numToShrink) vals
  pure (name, shrunkVals)
  where
    shrinkVals 0 _ l = pure l
    shrinkVals _ 0 l = pure l
    shrinkVals _ _ [] = pure []
    shrinkVals numShrinkable numToShrink (h:t)
      | not (canShrinkAbiValue h) = (h:) <$> shrinkVals numShrinkable numToShrink t
      | otherwise = do
          -- We want to pick which ones to shrink uniformly from the vals list.
          -- Odds of shrinking one element is numToShrink/numShrinkable.
          shouldShrink <- fromList [(True, numToShrink), (False, numShrinkable-numToShrink)]
          h' <- if shouldShrink then shrinkAbiValue h else pure h
          let
            numShrinkable' = numShrinkable-1
            numToShrink' = if shouldShrink then numToShrink-1 else numToShrink
          (h':) <$> shrinkVals numShrinkable' numToShrink' t

-- | Given an 'AbiValue', generate a random \"similar\" value of the same 'AbiType'.
-- The flag is that of 'mutateNum'.
mutateAbiValue :: MonadRandom m => Bool -> AbiValue -> m AbiValue
mutateAbiValue smallSteps = \case
  AbiUInt n x -> getRandomR (0, 9 :: Int) >>= -- 10% of chance of mutation
                 \case 0 -> fixAbiUInt n <$> mutateNum smallSteps x
                       _ -> pure $ AbiUInt n x
  AbiInt n x -> getRandomR (0, 9 :: Int) >>= -- 10% of chance of mutation
                \case 0 -> fixAbiInt n <$> mutateNum smallSteps x
                      _ -> pure $ AbiInt n x

  AbiAddress x -> pure $ AbiAddress x -- Address are not mutated at all
  AbiBool _ -> genAbiValue AbiBoolType -- Booleans are regenerated
  AbiBytes n b -> do fs <- replicateM n getRandom
                     xs <- mutateLL (Just n) (BS.pack fs) b
                     pure $ AbiBytes n xs

  AbiBytesDynamic b -> AbiBytesDynamic <$> mutateLL Nothing mempty b
  AbiString b -> AbiString <$> mutateLL Nothing mempty b
  AbiArray n t l -> do fs <- replicateM n $ genAbiValue t
                       xs <- mutateLL (Just n) (V.fromList fs) l
                       pure $ AbiArray n t xs

  AbiArrayDynamic t l -> AbiArrayDynamic t <$> mutateLL Nothing mempty l
  AbiTuple v -> AbiTuple <$> traverse (mutateAbiValue smallSteps) v
  AbiFunction a sel -> pure $ AbiFunction a sel

-- | Given a 'SolCall', generate a random \"similar\" call with the same 'SolSignature'.
-- Note that this function will mutate a *single* argument (if any)
mutateAbiCall :: MonadRandom m => Bool -> SolCall -> m SolCall
mutateAbiCall smallSteps = traverse f
  where f [] = pure []
        f xs = do k <- getRandomR (0, length xs - 1)
                  mv <- mutateAbiValue smallSteps $ xs !! k
                  return $ replaceAt mv xs k

mutateAbiValueWith :: MonadRandom m => GenDict -> AbiValue -> m AbiValue
mutateAbiValueWith dict = \case
  AbiAddress x -> getRandomR (0, 6 :: Int) >>= \case
    0 -> genActiveAddress dict
    _ -> pure $ AbiAddress x
  AbiTuple v -> AbiTuple <$> traverse (mutateAbiValueWith dict) v
  v -> mutateAbiValue dict.smallSteps v

mutateAbiCallWith :: MonadRandom m => GenDict -> SolCall -> m SolCall
mutateAbiCallWith dict = traverse f
  where f [] = pure []
        f xs = do k <- getRandomR (0, length xs - 1)
                  mv <- mutateAbiValueWith dict $ xs !! k
                  return $ replaceAt mv xs k

-- Generation, with dictionary

-- | Given a generator taking an @a@ and returning a @b@ and a way to get @b@s associated with some
-- @a@ from a 'GenDict', return a generator that takes an @a@ and either synthesizes new @b@s with the
-- provided generator or uses the 'GenDict' dictionary (when available).
genWithDict
  :: (Eq a, Ord a, MonadRandom m)
  => GenDict
  -> Map a (Set b)
  -> (a -> m b)
  -> a
  -> m b
genWithDict genDict m g t = do
  r <- getRandom
  let maybeValM = if genDict.pSynthA >= r then fromDict else pure Nothing
      fromDict = case Map.lookup t m of
                   Nothing -> pure Nothing
                   Just cs -> Just <$> rElem' cs
  fromMaybe <$> g t <*> maybeValM

-- | A small number of dummy addresses
pregenAdds :: [Addr]
pregenAdds = [i*0xffffffff | i <- [1 .. 3]]

pregenAbiAdds :: [AbiValue]
pregenAbiAdds = map (AbiAddress . fromIntegral) pregenAdds

-- | Synthesize a random 'AbiValue' given its 'AbiType'. Requires a dictionary.
-- Only produce lists with number of elements in the range [1, 32]
genAbiValueM :: MonadRandom m => GenDict -> AbiType -> m AbiValue
genAbiValueM genDict = genAbiValueM' genDict "" 0

genAbiValueM' :: MonadRandom m => GenDict -> Text -> Int -> AbiType -> m AbiValue
genAbiValueM' genDict funcName depth t =
  let go = \case
        AbiUIntType n         -> fixAbiUInt n . fromInteger <$> (if genDict.activeContracts then join (Random.weighted [(getRandomUint n, 1), (getRandomUintLog n, 1)]) else getRandomUint n)
        AbiIntType n          -> fixAbiInt n . fromInteger <$> getRandomInt n
        AbiAddressType        -> rElem $ NE.fromList pregenAbiAdds
        AbiBoolType           -> AbiBool <$> getRandom
        AbiBytesType n        -> AbiBytes n . BS.pack . take n <$> getRandoms
        AbiBytesDynamicType   ->
          let
            filteredSigs = filter ((/= funcName) . fst) genDict.callbackSigs
          in if null filteredSigs || depth >= 2 then
               liftM2 (\n -> AbiBytesDynamic . BS.pack . take n)
                 (getRandomR (1, 32)) getRandoms
             else
               join $ Random.weighted
                 [ (do
                     sig@(_, types) <- uniform filteredSigs
                     params <- V.fromList <$> mapM (genAbiValueM' genDict "" $ depth + 1) types
                     pure $ AbiBytesDynamic (abiCalldata (encodeSig sig) params), 9)
                 , (liftM2 (\n -> AbiBytesDynamic . BS.pack . take n)
                     (getRandomR (1, 8)) getRandoms, 1)
                 ]
        AbiStringType         -> liftM2 (\n -> AbiString       . BS.pack . take n)
                                        (getRandomR (1, 32)) getRandoms
        AbiArrayDynamicType t' -> fmap (AbiArrayDynamic t') $ getRandomR (1, 32)
                                 >>= flip V.replicateM (genAbiValueM' genDict funcName (depth + 1) t')
        AbiArrayType n t'      -> AbiArray n t' <$> V.replicateM n (case t' of
          AbiUIntType bits | n <= 8, genDict.activeContracts -> do
            small <- getRandomR (0 :: Int, 3)
            if small == 0
              then AbiUInt bits . fromIntegral <$> getRandomR (0 :: Integer, min 15 (2 ^ bits - 1))
              else genAbiValueM' genDict funcName (depth + 1) t'
          _ -> genAbiValueM' genDict funcName (depth + 1) t')
        AbiTupleType v        -> AbiTuple <$> traverse (genAbiValueM' genDict funcName (depth + 1)) v
        AbiFunctionType       -> AbiFunction <$> rElem (NE.fromList pregenAdds)
                                             <*> (FunctionSelector <$> getRandom)
  in case genDict.valueRule of
    MedusaValues | Just value <- medusaValue genDict t -> value
    _ | AbiAddressType <- t, genDict.activeContracts, not (null genDict.activeAddrs) -> genActiveAddress genDict
      | AbiAddressType <- t -> genWithDict genDict { pSynthA = genDict.pKnownAddress } genDict.constants go t
      | otherwise -> genWithDict genDict genDict.constants go t

-- | Given a 'SolSignature', generate a random 'SolCall' with that signature,
-- possibly with a dictionary.
genAbiCallM :: MonadRandom m => GenDict -> SolSignature -> m SolCall
genAbiCallM genDict (name, types) = do
  let genVals = zipWithM (flip (genAbiValueM' genDict name)) types (repeat 0)
  case genDict.valueRule of
    -- no whole calls from before, and nothing on top of the values
    MedusaValues -> (name,) <$> genVals
    EchidnaValues -> do
      solCall <- genWithDict genDict
                             genDict.wholeCalls
                             (const ((name,) <$> genVals))
                             (name, types)
      if genDict.activeContracts then mutateAbiCallWith genDict solCall else mutateAbiCall genDict.smallSteps solCall

-- | Given a list of 'SolSignature's, generate a random 'SolCall' for one,
-- possibly with a dictionary.
genInteractionsM
  :: MonadRandom m
  => GenDict
  -> NonEmpty SolSignature
  -> m SolCall
genInteractionsM genDict solSignatures =
  rElem solSignatures >>= genAbiCallM genDict

-- | How many bytes a call with these arguments has, without encoding them.
calldataLengthOf :: [AbiValue] -> Int
calldataLengthOf args = 4 + sum (inTuple <$> args)
  where
  -- something of a dynamic type stands behind the others, and an offset in its place
  inTuple arg = contents arg + (if abiKind (abiValueType arg) == Dynamic then 32 else 0)
  contents = \case
    AbiBytesDynamic bs -> 32 + padded bs
    AbiString bs -> 32 + padded bs
    AbiArrayDynamic _ values -> 32 + sum (inTuple <$> values)
    AbiArray _ _ values -> sum (inTuple <$> values)
    AbiTuple values -> sum (inTuple <$> values)
    _ -> 32
  padded bs = 32 * ((BS.length bs + 31) `div` 32)

-- Values as Medusa makes them. The files named here are in its folder
-- fuzzing/valuegeneration, the numbers are in fuzzing/fuzzer.go:886-903.

-- | The dictionary for a worker with these rules. With Medusa's values it has
-- what Medusa starts with, and not the times, the limits of the types and the
-- neighbours of the constants that Echidna adds: a step of arithmetic takes any
-- two integers, so each one more makes a given pair rarer.
dictFor :: Core.Rules -> GenDict -> GenDict
dictFor rules dict = case rules.values of
  EchidnaValues -> dict { pKnownAddress = maybe dict.pKnownAddress (max dict.pKnownAddress) rules.addressShare }
  MedusaValues -> dict
    { valueRule = MedusaValues
    , arithmetic = rules.arithmetic
    , constants = Map.unionWith Set.union start $ Map.differenceWith without dict.constants dict.sourceConstants
    , sourceConstants = start
    , integers = startIntegers dict
        <> Set.map toInteger (dict.dictValues `Set.difference` numbers dict.sourceConstants)
    }
  where
  -- a type of which nothing is left has to go: nobody can pick a value from an empty set
  without values others = let left = values `Set.difference` others in if null left then Nothing else Just left
  start = hashMapBy abiValueType dict.medusaStart.others

-- | The integers that a worker with 'MedusaValues' never forgets: those of the
-- source, and some that a step of arithmetic needs, generator_mutational.go:97-100.
startIntegers :: GenDict -> Set Integer
startIntegers dict = dict.medusaStart.integers <> Set.fromList [0, 1, -1, 2]

-- | A value of a type for which Medusa has a rule of its own. Bytes, strings,
-- and how long an array is stay as Echidna makes them.
medusaValue :: MonadRandom m => GenDict -> AbiType -> Maybe (m AbiValue)
medusaValue dict = \case
  AbiUIntType n  -> Just $ AbiUInt n . fromInteger <$> medusaInt dict Nothing False n
  AbiIntType n   -> Just $ AbiInt n . fromInteger <$> medusaInt dict Nothing True n
  AbiAddressType | dict.activeContracts, not (null dict.activeAddrs) -> Just $ genActiveAddress dict
  AbiAddressType | dict.knownAddresses -> Just $ do
    fromRun <- withChance 0.75
    case Map.lookup AbiAddressType dict.constants of
      Just known | fromRun && not (null known) -> rElem' known
      _ -> rElem $ NE.fromList pregenAbiAdds
  AbiAddressType -> Just $ do
    -- generator_mutational.go:381-397, fuzzer.go:889
    random <- withChance 0.05
    case Map.lookup AbiAddressType dict.constants of
      Just known | not random && not (null known) -> rElem' known
      _ -> randomAddress
  AbiBoolType    -> Just $ AbiBool <$> getRandom -- generator_random.go:77-79
  _              -> Nothing

-- | An integer of this many bits, generator_mutational.go:149-189. Half of them
-- are random. The others start from the given value, or without one from any
-- integer of the dictionary, and may then take one step of arithmetic with
-- another integer of the dictionary. What does not fit is wrapped around.
medusaInt :: MonadRandom m => GenDict -> Maybe Integer -> Bool -> Int -> m Integer
medusaInt dict start signed bits = do
  random <- withChance 0.5 -- fuzzer.go:890
  if random then (if dict.activeContracts && not signed then join (Random.weighted [(getRandomR (lowest, highest), 1), (getRandomUintLog bits, 2)]) else getRandomR (lowest, highest)) else do
    value <- wrap <$> maybe known pure start
    steps <- if dict.arithmetic then getRandomR (0, 1 :: Int) else pure 0 -- fuzzer.go:887-888
    if steps == 0 then pure value else do
      operation <- uniform operations
      wrap . operation value <$> known
  where
  (lowest, highest)
    | signed = (-(2 ^ (bits - 1)), 2 ^ (bits - 1) - 1)
    | otherwise = (0, 2 ^ bits - 1)
  -- utils/integer_utils.go:13-40
  wrap x = lowest + (x - lowest) `mod` (2 ^ bits)

  -- an integer of the dictionary, or an end of the range
  known = do
    i <- getRandomR (0, Set.size dict.integers + length ends - 1)
    pure $ if i < length ends then ends !! i else Set.elemAt (i - length ends) dict.integers
  ends = if signed then [lowest, highest] else [highest]

  -- generator_mutational.go:116-145. Where nothing can be divided by zero, the
  -- one gives 1 and the other leaves the value
  operations = [(+), (-), (*), quotient, remainder]
  quotient x y = if y == 0 then 1 else (x - remainder x y) `div` y
  -- as in Go never negative
  remainder x y = if y == 0 then x else x `mod` abs y

randomAddress :: MonadRandom m => m AbiValue
randomAddress = AbiAddress . fromInteger <$> getRandomR (0, 2 ^ (160 :: Int) - 1)

withChance :: MonadRandom m => Float -> m Bool
withChance chance = (< chance) <$> getRandom

-- | Change the values of a call that was run before, each with a chance of
-- 10% (fuzzer.go:893-901, abi_values.go:110-290).
mutateCallMedusa :: MonadRandom m => GenDict -> SolCall -> m SolCall
mutateCallMedusa dict = traverse (traverse change)
  where
  change value = case value of
    AbiUInt n x -> rarely value $ AbiUInt n . fromInteger <$> changeInt (toInteger x) False n
    AbiInt n x -> rarely value $ AbiInt n . fromInteger <$> changeInt (toInteger x) True n
    -- not one of the dictionary, generator_mutational.go:400-407
    AbiAddress _ | dict.knownAddresses, Just new <- medusaValue dict AbiAddressType -> rarely value new
                 | otherwise -> rarely value randomAddress
    AbiBool _ -> rarely value $ AbiBool <$> getRandom
    -- of these each part is a value of its own
    AbiArray n t values -> AbiArray n t <$> traverse change values
    AbiArrayDynamic t values -> AbiArrayDynamic t <$> traverse change values
    AbiTuple values -> AbiTuple <$> traverse change values
    _ -> rarely value $ mutateAbiValue False value
  rarely value new = withChance 0.1 >>= \yes -> if yes then new else pure value
  -- generator_mutational.go:496-509, fuzzer.go:902
  changeInt x signed n = do
    fromNothing <- withChance 0.5
    medusaInt dict (if fromNothing then Nothing else Just x) signed n

abiCalldata :: Text -> Vector AbiValue -> ByteString
abiCalldata s xs = BSLazy.toStrict . runPut $ do
  putWord32be (abiKeccak (encodeUtf8 s)).unFunctionSelector
  putAbi (AbiTuple xs)
