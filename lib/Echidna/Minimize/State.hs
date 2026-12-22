{-# LANGUAGE GADTs #-}

-- | A canonical, byte-exact view of everything in a 'VM' that can influence a
-- later transaction, used by "Echidna.Minimize" to prove that two runs reach
-- the same state.
--
-- == What is compared
--
-- Every constructor of 'Field' up to 'AccTStorage' is one part of the state.
-- A state is turned into a sorted list of entries ('canonicalState'), and two
-- states are equal when the serialized lists are the same bytes.
--
-- == What is left out, and why it cannot influence a later transaction
--
-- hevm references are to the patched revision pinned in @flake.nix@. Every
-- transaction that executes code goes through 'Echidna.Transaction.setupTx',
-- which first calls hevm's @resetState@ (EVM.hs).
--
-- * @result@, @state@ (all of 'FrameState': stack, memory, calldata, gas,
--   returndata, and also the prank fields @overrideCaller@ and @resetCaller@),
--   @frames@, @traces@: @resetState@ replaces them with blank values. So a
--   prank never outlives its transaction. One reader comes before
--   @resetState@: if the destination has self-destructed, @execTxWith@
--   returns at once and leaves the old @result@ and @state@ in place, where
--   the assertion checks would see them. That is why the outcome of the
--   target call ('observedEntries') includes the parts the checks read.
-- * @logs@, @pathsVisited@, @iterations@, @constraints@, @keccakPreImgs@:
--   cleared before each transaction by 'Echidna.Exec.resetTxTransientState'.
-- * @burned@: a counter. hevm only adds to it and subtracts from it; Echidna
--   only reports it.
-- * @tx.gasprice@, @tx.origin@, @tx.subState@ (except @selfdestructs@),
--   @tx.recordingStorageAccesses@, @tx.recordedStorageReads@,
--   @tx.recordedStorageWrites@, @tx.txReversion@: overwritten by @setupTx@
--   for every call. A 'NoCall' leaves them alone but executes no code.
-- * @config.traceEnabled@: overwritten by @execTxWith@; only gates traces.
-- * @srcLookup@: a function for error messages; Echidna never sets it.
-- * @forks[i].pathsVisited@: @selectFork@ stores it and never reads it back.
-- * Per contract, @codehash@, @opIxMap@ and @codeOps@: functions of @code@.
--   Every place that sets @code@ (@initialContract@, @replaceCode@,
--   @replaceCodeEtch@) computes them from the new code.
--
-- == Values that are not loaded
--
-- hevm loads contracts and slots of an RPC fork on first use. A run that
-- skipped a call may therefore lack an account or slot which the other run
-- has only read. Such an entry is the same as one holding the fork's value,
-- so entries equal to the fork's value ('Baseline') are omitted from both
-- sides. Not every absent value is zero: for an @external@ contract an absent
-- slot has the fork's value, otherwise it is zero. If the fork's value is not
-- known, the entry is kept, so it differs from an absent one.
--
-- hevm does look at absence itself in a few places, always without loading:
-- @accountExists@ (the new-account part of the cost of CALL and SELFDESTRUCT),
-- @SSTORE@ (an absent slot counts as zero in the gas cost), @collision@
-- (CREATE onto a fork address that is not loaded), and @callChecks@ and
-- @touchAddress@ (value sent from, or a contract created by, a pranked address
-- that is not loaded). So on a fork, equal canonical states do not by
-- themselves guarantee equal gas, and these cases, for later calls. The
-- checker therefore also executes the target from both states and compares
-- what it does.
module Echidna.Minimize.State
  ( Field(..)
  , Key(..)
  , Value(..)
  , Entries
  , Mask
  , noMask
  , maskFields
  , Difference(..)
  , ppKey
  , ppDifference
  , Baseline(..)
  , readBaseline
  , resolveBaseline
  , unknownOnFork
  , canonicalState
  , resultEntries
  , logEntries
  , observedEntries
  , differences
  , serialize
  , hashBytes
  ) where

import Control.Concurrent.MVar (readMVar)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as B
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (intToDigit)
import Data.Foldable (toList)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import System.Timeout (timeout)
import UnliftIO.Async (pooledForConcurrentlyN_)

import EVM (emptyContract)
import EVM.Fetch qualified as Fetch
import EVM.Types hiding (BlockNumber, Env, GT, LT, TxValue)
import EVM.Types qualified as EVM

import Echidna.Onchain (safeFetchContractFrom, safeFetchSlotFrom)
import Echidna.Types.Config (Env(..), EConfig(..))

-- | One compared part of a state, or of what a call does.
data Field
  -- Parts of the state before or after a call
  = BlockCoinbase | BlockTimestamp | BlockNumber | BlockPrevRandao
  | BlockGasLimit | BlockBaseFee | BlockMaxCodeSize | BlockSchedule
  | EnvChainId | EnvFreshAddresses | EnvFreshGasVals
  | TxGasLimit | TxPriorityFee | TxToAddr | TxValue | TxIsCreate | TxFloorGas
  | TxSelfdestructs -- ^ read by the next call before it is reset
  | VmAllowFFI | VmBaseState | VmFreshVar | VmExploreDepth | VmMergeState
  | VmLabels | VmOsEnv | VmExpectedRevert | VmCurrentFork | VmForkUrl
  | AccCode | AccNonce | AccBalance
  | AccExternal -- ^ decides what an absent slot means
  | AccCollides -- ^ storage map not empty on an otherwise empty account; read by CREATE
  | AccOrigStorage -- ^ never refreshed between calls here; feeds SSTORE gas
  | AccStorage | AccTStorage
  -- What a call does
  | CallResult | CallLog | CallObserved | CallCoverage
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Where an entry belongs. The order of the constructor fields is the order
-- of the canonical list.
data Key = Key
  { scope :: !Int         -- ^ 0 for the active state, i + 1 for @forks[i]@
  , account :: !(Maybe Addr)
  , field :: !Field
  , index :: !W256        -- ^ slot, or position for lists
  } deriving (Eq, Ord, Show)

data Value
  = Word !W256 -- ^ the same as its 32 bytes, but cheap to compare
  | Bytes !ByteString
  | Opaque !Text -- ^ not concrete; never equal to anything
  deriving (Show)

type Entries = [(Key, Value)]

-- | Entries to ignore. Only 'noMask' gives a proof; other masks exist for the
-- mutation tests and for measurements.
type Mask = Key -> Bool

noMask :: Mask
noMask = const False

maskFields :: [Field] -> Mask
maskFields fs = \k -> k.field `elem` fs

data Difference = Difference
  { key :: !Key
  , left :: !(Maybe Value)
  , right :: !(Maybe Value)
  } deriving (Show)

ppKey :: Key -> Text
ppKey k = fork <> maybe "" (\a -> "contract " <> showT a <> " ") k.account <> showT k.field <> ix
  where
  fork = if k.scope == 0 then "" else "fork " <> showT (k.scope - 1) <> " "
  ix | k.field `elem` [AccStorage, AccOrigStorage, AccTStorage] = " slot " <> showT k.index
     | k.field == CallLog = " #" <> showT (toInteger k.index)
     | otherwise = ""

-- | Describe a difference, naming the two sides.
ppDifference :: Text -> Text -> Difference -> Text
ppDifference l r d = ppKey d.key <> ": " <> l <> "=" <> val d.left <> ", " <> r <> "=" <> val d.right
  where
  val = \case
    Nothing -> "<default>"
    Just (Opaque t) -> "<not concrete: " <> T.take 80 t <> ">"
    Just (Word w) -> showT w
    Just (Bytes b)
      | BS.length b <= 64 -> hex b
      | otherwise -> hex (BS.take 32 b) <> "...(" <> showT (BS.length b) <> " bytes, " <> hashBytes b <> ")"
  hex b = "0x" <> T.concat [ T.pack [intToDigit (fromIntegral (w `div` 16)), intToDigit (fromIntegral (w `mod` 16))] | w <- BS.unpack b ]

showT :: Show a => a -> Text
showT = T.pack . show

-- | What the RPC fork holds, as far as the session knows it. Taken once per
-- comparison so that both sides are judged by the same knowledge.
data Baseline
  = NoFork -- ^ no RPC: 'Echidna.Exec.execTxWith' answers with an empty account and zero
  | Fork
      { contracts :: !(Map Addr Fetch.RPCContract)
      , codeless :: !(Set Addr)
        -- ^ Accounts the RPC answered for and which have no code. hevm calls
        -- this a fetch failure and uses an empty account with no balance, on
        -- every host. It is not an RPC error; those are retried.
      , slots :: !(Map (Addr, W256) W256)
      }

readBaseline :: Env -> IO Baseline
readBaseline env = case env.cfg.rpcUrl of
  Nothing -> pure NoFork
  Just _ -> do
    cache <- readMVar env.fetchSession.sharedCache
    codeless <- readMVar env.fetchSession.failedContracts
    pure Fork { contracts = cache.contractCache, codeless, slots = cache.slotCache }

-- | Fetch the fork's value of everything the given states changed without
-- reading it first (a plain @x = 5@ does not load the slot), so that the
-- canonical form does not depend on what a host happens to have loaded. Only
-- adds to the session's cache. Gives up after the given number of seconds, and
-- says whether everything is known now; what is not stays unknown. With 0
-- seconds it fetches nothing.
resolveBaseline :: Env -> Int -> [VM Concrete] -> IO Bool
resolveBaseline env seconds vms = case env.cfg.rpcUrl of
  Nothing -> pure True
  Just url -> do
    base <- readBaseline env
    let
      urls = url : env.cfg.fallbackRpcUrls
      block = maybe Fetch.Latest (Fetch.BlockNumber . fromIntegral) env.cfg.rpcBlock
      session = env.fetchSession
      allContracts = concatMap (\vm -> Map.toList vm.env.contracts
                                    ++ concatMap (Map.toList . forkContracts) (toList vm.forks)) vms
      missingSlots = Set.toList $ Set.fromList
        [ (a, s)
        | (LitAddr a, c) <- allContracts, c.external
        , ConcreteStore m <- [c.storage]
        , s <- Map.keys m
        , not (Map.member (a, s) base.slots) ]
      missingAccounts = Set.toList $ Set.fromList
        [ a
        | (LitAddr a, c) <- allContracts
        , looksEmpty c, not (Map.member a base.contracts), not (Set.member a base.codeless) ]
    if null missingSlots && null missingAccounts then pure True else
      fmap isJust . timeout (seconds * 1_000_000) $ do
        pooledForConcurrentlyN_ 8 missingAccounts $ \a -> safeFetchContractFrom env.forkContracts session block urls a
        pooledForConcurrentlyN_ 8 missingSlots $ \(a, s) -> safeFetchSlotFrom session block urls a s
  where
  forkContracts :: ForkState -> Map (Expr EAddr) Contract
  forkContracts f = f.env.contracts
  -- the only accounts not loaded from the fork that can equal the fork's
  looksEmpty c = not c.external && c.balance == Lit 0 && c.nonce == Just 0 && hasNoCode c

-- | Whether a storage slot was present on one side only and the fork's value of
-- it is not known, because it was written without being read. The two sides may
-- then be equal after all.
unknownOnFork :: Baseline -> Difference -> Bool
unknownOnFork base d = case (base, d.key.account) of
  (Fork { contracts, slots }, Just a) ->
    d.key.field == AccStorage && (isNothing d.left || isNothing d.right)
      && Map.member a contracts && not (Map.member (a, d.key.index) slots)
  _ -> False

hasNoCode :: Contract -> Bool
hasNoCode c = case c.code of
  RuntimeCode (ConcreteRuntimeCode bs) -> BS.null bs
  _ -> False

-- | The canonical entries of a state, sorted by 'Key'.
canonicalState :: Baseline -> VM Concrete -> Entries
canonicalState base vm =
  blockEntries 0 vm.block
  ++ envEntries 0 vm.env
  ++ [ g TxGasLimit (shown vm.tx.gaslimit)
     , g TxPriorityFee (shown vm.tx.priorityFee)
     , g TxToAddr (addrValue vm.tx.toAddr)
     , g TxValue (wordValue vm.tx.value)
     , g TxIsCreate (shown vm.tx.isCreate)
     , g TxFloorGas (shown vm.tx.txdataFloorGas)
     , g TxSelfdestructs (shown vm.tx.subState.selfdestructs)
     , g VmAllowFFI (shown vm.config.allowFFI)
     , g VmBaseState (shown vm.config.baseState)
     , g VmFreshVar (shown vm.freshVar)
     , g VmExploreDepth (shown vm.exploreDepth)
     , g VmMergeState (shown vm.mergeState)
     , g VmLabels (shown (Map.toList vm.labels))
     , g VmOsEnv (shown (Map.toList vm.osEnv))
     , g VmExpectedRevert (shown vm.expectedRevert)
     , g VmCurrentFork (shown vm.currentFork)
     ]
  ++ contractsEntries base 0 vm.env.contracts
  ++ concat (zipWith forkEntries [1..] (toList vm.forks))
  where
  g f v = (Key 0 Nothing f 0, v)
  forkEntries :: Int -> ForkState -> Entries
  forkEntries i f =
    blockEntries i f.block
    ++ envEntries i f.env
    ++ [(Key i Nothing VmForkUrl 0, shown f.urlOrAlias)]
    ++ contractsEntries base i f.env.contracts

blockEntries :: Int -> Block -> Entries
blockEntries i b =
  [ g BlockCoinbase (addrValue b.coinbase)
  , g BlockTimestamp (wordValue b.timestamp)
  , g BlockNumber (wordValue b.number)
  , g BlockPrevRandao (Word b.prevRandao)
  , g BlockGasLimit (shown b.gaslimit)
  , g BlockBaseFee (Word b.baseFee)
  , g BlockMaxCodeSize (Word b.maxCodeSize)
  , g BlockSchedule (shown b.schedule)
  ]
  where g f v = (Key i Nothing f 0, v)

envEntries :: Int -> EVM.Env -> Entries
envEntries i e =
  [ (Key i Nothing EnvChainId 0, Word e.chainId)
  , (Key i Nothing EnvFreshAddresses 0, shown e.freshAddresses)
  , (Key i Nothing EnvFreshGasVals 0, shown e.freshGasVals)
  ]

contractsEntries :: Baseline -> Int -> Map (Expr EAddr) Contract -> Entries
contractsEntries base i = concatMap one . Map.toAscList
  where
  one (LitAddr a, c) = contractEntries base i a c
  one (a, _) = [(Key i Nothing AccCode 0, Opaque (showT a))]

contractEntries :: Baseline -> Int -> Addr -> Contract -> Entries
contractEntries base i a c = header ++ slotsOf AccOrigStorage zero c.origStorage
                                    ++ slotsOf AccStorage slotBase c.storage
                                    ++ slotsOf AccTStorage zero c.tStorage
  where
  k f = Key i (Just a) f
  header
    | headerIsBaseline = []
    | otherwise =
        [ codeEntry
        , (k AccNonce 0, shown c.nonce)
        , (k AccBalance 0, wordValue c.balance)
        , (k AccExternal 0, shown c.external)
        , (k AccCollides 0, shown collides)
        ]
  -- The kind of code is in the key, so that the code itself is not copied.
  codeEntry = case c.code of
    RuntimeCode (ConcreteRuntimeCode bs) -> (Key i (Just a) AccCode 0, Bytes bs)
    InitCode bs (ConcreteBuf rest) -> (Key i (Just a) AccCode 1, Bytes (bs <> rest))
    other -> (Key i (Just a) AccCode 2, Opaque (T.take 200 (showT other)))
  -- hevm's 'collision' also looks at whether the storage map has any key, even
  -- one holding zero. Only relevant if the account is otherwise empty.
  collides = c.nonce == Just 0 && hasNoCode c && case c.storage of
    ConcreteStore m -> not (Map.null m)
    _ -> True
  headerIsBaseline = not collides && case base of
    NoFork -> sameAs False "" (Just 0) 0
    Fork { contracts, codeless }
      | Just r <- Map.lookup a contracts, ByteStringS code <- r.code -> sameAs True code (Just r.nonce) r.balance
      | Set.member a codeless -> sameAs False "" emptyContract.nonce 0
      | otherwise -> False
  sameAs external code nonce balance =
    c.external == external && c.nonce == nonce && c.balance == Lit balance && case c.code of
      RuntimeCode (ConcreteRuntimeCode bs) -> bs == code
      _ -> False
  zero _ = Just 0
  -- Absent slots of an external contract are fetched; of others, zero.
  slotBase s = case base of
    Fork { slots } | c.external -> Map.lookup (a, s) slots
    _ -> Just 0
  slotsOf f baseOf = \case
    ConcreteStore m -> [ (k f s, Word v) | (s, v) <- Map.toAscList m, baseOf s /= Just v ]
    other -> [(k f 0, Opaque (T.take 200 (showT other)))]

wordValue :: Expr EWord -> Value
wordValue = \case
  Lit w -> Word w
  WAddr (LitAddr a) -> Word (fromIntegral a)
  other -> Opaque (showT other)

addrValue :: Expr EAddr -> Value
addrValue = \case
  LitAddr a -> Bytes (word160Bytes a)
  other -> Opaque (showT other)

bufValue :: Word -> Expr Buf -> Value
bufValue tag = \case
  ConcreteBuf bs -> Bytes (BS.cons (fromIntegral tag) bs)
  other -> Opaque (T.take 200 (showT other))

shown :: Show a => a -> Value
shown = Bytes . LBS.toStrict . B.toLazyByteString . B.stringUtf8 . show

-- | Result kind and return or revert data.
resultEntries :: VMResult Concrete -> Entries
resultEntries r = [(Key 0 Nothing CallResult 0, resultValue r)]

resultValue :: VMResult Concrete -> Value
resultValue = \case
  VMSuccess b -> bufValue 0 b
  VMFailure (Revert b) -> bufValue 1 b
  VMFailure e -> Bytes (BS.cons 2 (BS8.pack (show e)))
  HandleEffect e -> Opaque (showT e)

-- | One entry per log, in the given order.
logEntries :: [Expr Log] -> Entries
logEntries = zipWith one [0..]
  where
  one i l = (Key 0 Nothing CallLog i, logValue l)
  logValue = \case
    LogEntry a (ConcreteBuf d) ts
      | Just a' <- concrete a, Just ts' <- traverse concrete ts ->
          Bytes $ frame (a' : d : ts')
    other -> Opaque (T.take 200 (showT other))
  concrete t = case wordValue t of
    Word w -> Just (word256Bytes w)
    _ -> Nothing

-- | The parts of the finished VM which "Echidna.Test" reads to decide whether
-- a call failed an assertion or destroyed a contract. The self-destructed
-- contracts count only if the call succeeded: a call that reverted destroyed
-- none, and the list is still the one of the call before it.
--
-- Property and optimization tests are not covered: they execute more calls on
-- the state after the target.
observedEntries :: VM Concrete -> Entries
observedEntries vm = zipWith (\i v -> (Key 0 Nothing CallObserved i, v)) [0..]
  [ maybe (Bytes "") resultValue vm.result
  , bufValue 0 vm.state.calldata
  , wordValue vm.state.callvalue
  , addrValue vm.state.codeContract
  , case vm.result of
      Just (VMSuccess _) -> shown vm.tx.subState.selfdestructs
      _ -> Bytes ""
  ]

-- | The entries in which two canonical lists differ, lazily.
differences :: Mask -> Entries -> Entries -> [Difference]
differences masked = go
  where
  go [] ys = [ Difference k Nothing (Just v) | (k, v) <- ys, not (masked k) ]
  go xs [] = [ Difference k (Just v) Nothing | (k, v) <- xs, not (masked k) ]
  go xs@((kx, vx) : xs') ys@((ky, vy) : ys') = case compare kx ky of
    LT -> [ Difference kx (Just vx) Nothing | not (masked kx) ] ++ go xs' ys
    GT -> [ Difference ky Nothing (Just vy) | not (masked ky) ] ++ go xs ys'
    EQ | sameValue vx vy || masked kx -> go xs' ys'
       | otherwise -> Difference kx (Just vx) (Just vy) : go xs' ys'
  sameValue (Word a) (Word b) = a == b
  sameValue (Bytes a) (Bytes b) = a == b
  sameValue _ _ = False

-- | The canonical bytes. 'Nothing' if something is not concrete. Every part
-- is preceded by its length, so different lists give different bytes.
serialize :: Entries -> Maybe ByteString
serialize entries = LBS.toStrict . B.toLazyByteString . mconcat <$> traverse one entries
  where
  one (k, v) = do
    b <- case v of { Word w -> Just (word256Bytes w); Bytes b -> Just b; Opaque _ -> Nothing }
    pure . foldMap framed $
      [ BS8.pack (show k.scope), maybe "" word160Bytes k.account, BS8.pack (show k.field), word256Bytes k.index, b ]

frame :: [ByteString] -> ByteString
frame = LBS.toStrict . B.toLazyByteString . foldMap framed

framed :: ByteString -> B.Builder
framed b = B.word64BE (fromIntegral (BS.length b)) <> B.byteString b

hashBytes :: ByteString -> Text
hashBytes b = "0x" <> T.justifyRight 64 '0' (T.drop 2 (showT (keccak' b)))

