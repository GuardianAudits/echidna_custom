{-# LANGUAGE GADTs #-}

-- | Fuzz workers whose calls are chosen by the invariant fuzzer of Foundry. That
-- is Rust code, the core, one for each such worker (@evm2/src/cores.rs@ says how
-- it is used). Here it gets what it needs to know after setUp, and its calls
-- become 'Tx'. They then run like those of any other worker, with the same
-- coverage, tests, corpus files and shrinking. What a call did is told to the
-- core in Rust, where the call runs, see 'Echidna.Evm2.callEvm2'.
module Echidna.Foundry
  ( FoundryCore
  , withCore
  , beginRun
  , nextCall
  , Next(..)
  , endRun
  , importSequence
  , shareOf
  , numbersOf
  -- * For the tests
  , functionsOf
  , targetsOf
  , decodeCall
  , calldataOf
  , onlyCalls
  ) where

import Control.Exception (bracket, throwIO)
import Control.Monad (forM, void)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (evalStateT)
import Data.Binary.Get (runGetOrFail)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (fold, toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Vector qualified as V
import Data.Word (Word32, Word64)
import Foreign (Ptr, alloca, intPtrToPtr, peek)
import Foreign.C.Types (CSize)

import EVM.ABI
import EVM.Dapp (DappInfo(..))
import EVM.Solidity (Method(..), Mutability(..), SolcContract(..))
import EVM.Types hiding (Env, Log, word)

import Echidna.ABI (encodeSig, fallback, hashSig)
import Echidna.ABI qualified as Echidna (abiCalldata)
import Echidna.Evm2 (startWorker)
import Echidna.Evm2.Foreign
import Echidna.Evm2.Words
import Echidna.Exec (execTx)
import Echidna.SourceAnalysis.Literals (Literals(..))
import Echidna.SourceMapping (lookupUsingCodehash)
import Echidna.Transaction (callableContracts)
import Echidna.Types.Campaign (CampaignConf(..), CoreNumbers(..), getNFuzzWorkers)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(..), coreOf)
import Echidna.Types.Evm2 (Core, Shared(..), Worker(..))
import Echidna.Types.Signature (ContractA, SolSignature)
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), basicTx)
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerType(..))
import Echidna.Types.World (World(..))
import Echidna.Worker (pushCampaignEvent)

data FoundryCore = FoundryCore
  { core      :: Ptr Core
  , worker    :: Worker
    -- ^ The machine in which the calls run
  , functions :: Functions
  , place     :: (Int, Int)
    -- ^ Its number among the foundry workers, and how many these are
  , senders   :: Set Addr
  , gone      :: Tx -> Bool
    -- ^ Is it a call of a function that the contract no longer has? In a corpus
    -- of an older version there are many. They do nothing but revert.
  , gasOfCall :: Word64
  , works     :: IORef Bool
    -- ^ Until it fails
  , report    :: String -> IO ()
  }

-- | The functions that may be called, by the address and the selector.
type Functions = Map (Addr, FunctionSelector) SolSignature

-- * The start

-- | Give a fuzz worker its core, as long as the action runs. The 'VM' is that
-- after setUp, the seed that of the campaign.
withCore :: Env -> Int -> VM Concrete -> Int -> (FoundryCore -> IO a) -> IO a
withCore env number vm seed = bracket (newCore env number vm seed) freeCore

newCore :: Env -> Int -> VM Concrete -> Int -> IO FoundryCore
newCore env number vm seed = do
  (shared, worker) <- startWorker env (env.coverageSlots V.! number) vm
  targets <- targetsOf env vm
  let start = settings env number seed
        . list address (toList env.world.senders)
        . list target targets
        . literals env.literals
  core <- withWords start (\p n -> answer (c_coreNew shared.base p n) (const word64)) >>= \case
    Right pointer -> pure $ intPtrToPtr $ fromIntegral pointer
    Left why -> throwIO $ userError $ "the Foundry core cannot start: " <> T.unpack why
  works <- newIORef True
  whole <- Map.fromList . catMaybes <$> traverse (functionsWithoutFallback env vm . fst . fst) targets
  pure FoundryCore
    { core, worker, works
    , functions = functionsOf [contract | (contract, _) <- targets]
    , place = placeOf env number
    , senders = env.world.senders
    , gone = \tx -> maybe False (Set.notMember $ selectorOf $ calldataOf tx.call) (Map.lookup tx.dst whole)
        && BS.length (calldataOf tx.call) >= 4
    , gasOfCall = env.cfg.txConf.txGas
    , report = pushCampaignEvent env . WorkerEvent number FuzzWorker . Log
    }

-- | After this no call is told to the core any more, not even one that it chose
-- before the worker was stopped.
freeCore :: FoundryCore -> IO ()
freeCore foundry = do
  writeIORef foundry.worker.asked Nothing
  c_coreFree foundry.core

-- | In the order of @evm2_core_new@. Foundry gives its first worker and the last
-- one of three or more a work of their own, so they are counted among themselves.
settings :: Env -> Int -> Int -> Words
settings env number seed =
  word place . word count . num (fromIntegral seed) . word env.cfg.campaignConf.seqLen
  . limit 32 txConf.maxTimeDelay . limit 32 txConf.maxBlockDelay
  . (1 :) . num txConf.maxValue
  . limit 64 txConf.maxGasprice
  . nothing . nothing . nothing -- how much the dictionary holds: Foundry's limits
  . no . no . no                -- saved states, calls between contracts, rejected calls
  . word 0                      -- values to make as large as possible
  where
    txConf = env.cfg.txConf
    (place, count) = placeOf env number
    nothing = word 0
    no = word 0
    -- a limit of 0 is that there is none of it: no waits, no gas price
    limit :: Int -> W256 -> Words
    limit bits n | n == 0 = nothing
                 | otherwise = (1 :) . (fromIntegral (min n (2 ^ bits - 1)) :)

-- | All functions of a contract whose source is known and that has no fallback
-- function: a call of a function that it does not have reverts without a reason.
functionsWithoutFallback :: Env -> VM Concrete -> Addr -> IO (Maybe (Addr, Set FunctionSelector))
functionsWithoutFallback env vm addr = do
  (_, source) <- lookupUsingCodehash env.codehashMap (vm.env.contracts Map.! LitAddr addr) env.dapp (snd <$> env.dapp.solcByHash)
  let own = Set.fromList [ hashSig $ encodeSig (m.name, snd <$> m.inputs) | m <- foldMap (Map.elems . (.abiMap)) source ]
      missing = head' [ n | n <- [maxBound :: Word32, maxBound - 1 ..], Set.notMember (FunctionSelector n) own ]
      calldata = BS.pack [ fromIntegral (missing `shiftR` bits) | bits <- [24, 16, 8, 0] ]
      probe = (basicTx "" [] (head' $ toList env.world.senders) addr env.cfg.txConf.txGas (0, 0)) { call = SolCalldata calldata }
  (result, _) <- runReaderT (execTx vm probe) env
  pure $ case (source, result) of
    (Just _, VMFailure (Revert (ConcreteBuf ""))) -> Just (addr, own)
    _ -> Nothing
  where head' = NE.head . NE.fromList

selectorOf :: ByteString -> FunctionSelector
selectorOf = FunctionSelector . BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 . BS.take 4

-- | The number of a foundry worker among those of its kind, and how many there are.
placeOf :: Env -> Int -> (Int, Int)
placeOf env number = (length $ takeWhile (< number) ofKind, length ofKind)
  where
    ofKind = [w | w <- [0 .. getNFuzzWorkers conf - 1], coreOf conf.cores w == Foundry]
    conf = env.cfg.campaignConf

-- | The contracts that an echidna worker would call too, each with its functions
-- and events as Solidity writes them. The fallback function has no signature.
targetsOf :: Env -> VM Concrete -> IO [(ContractA, [Text])]
targetsOf env vm = do
  callable <- callableContracts env env.world.highSignatureMap vm.env.contracts
  forM [ (addr, NE.fromList rest) | (addr, signatures) <- callable, let rest = NE.filter (/= fallback) signatures, not (null rest) ] $
    \contract@(addr, signatures) -> do
      (_, source) <- lookupUsingCodehash env.codehashMap (vm.env.contracts Map.! LitAddr addr) env.dapp (snd <$> env.dapp.solcByHash)
      pure (contract, declarations source $ toList signatures)

-- | These functions and the events of the contract. The core learns values from
-- results and events, and needs their types for that. Without the source only
-- the arguments are known.
declarations :: Maybe SolcContract -> [SolSignature] -> [Text]
declarations source signatures = (function <$> signatures) <> foldMap (map event . Map.elems . (.eventMap)) source
  where
    function signature = "function " <> encodeSig signature <> foldMap end (method signature)
    -- not by the selector: hevm's is wrong when an argument is a struct
    method signature = Map.lookup signature methods
    methods = Map.fromList [((m.name, snd <$> m.inputs), m) | m <- foldMap (Map.elems . (.abiMap)) source]
    end m = (if m.mutability == Payable then " payable" else "")
      <> (if null m.output then "" else " returns " <> inBrackets (abiTypeSolidity . snd <$> m.output))
    event (Event name anonymity arguments) = "event " <> name <> inBrackets (argument <$> arguments)
      <> (if anonymity == Anonymous then " anonymous" else "")
    argument (_, type', indexed) = abiTypeSolidity type' <> (if indexed == Indexed then " indexed" else "")
    inBrackets types = "(" <> T.intercalate "," types <> ")"

target :: (ContractA, [Text]) -> Words
target ((addr, _), declared) = address addr . text (T.pack $ show addr) . list text declared

-- | The numbers and strings of the source. The core finds the types they fit.
-- The reader leaves out the third kind, @hex"..."@.
literals :: Literals -> Words
literals found =
  list (num . fromInteger) (filter (< 2 ^ (256 :: Int)) $ Set.toList found.numbers)
  . list bytes (Set.toList found.strings)
  . word 0

functionsOf :: [ContractA] -> Functions
functionsOf contracts = Map.fromList
  [ ((addr, hashSig $ encodeSig signature), signature) | (addr, signatures) <- contracts, signature <- toList signatures ]

-- * Runs. One is a sequence that starts from the state after setUp.

-- | 'Nothing' when the core failed, now or earlier: then the worker has to find its
-- calls without it. A run that replays a file of the start corpus says which one:
-- how many files the core was given before it.
beginRun :: FoundryCore -> IO (Maybe (Maybe Int))
beginRun foundry = fromCore foundry (c_coreBegin foundry.core) $ const $ do
  -- the saved state to start from and the calls that lead to it: always none
  _ <- times word64
  _ <- times $ getCall foundry
  listToMaybe <$> times int

-- | The next call of the run. It has to run right after this, in the machine of
-- its worker or in hevm: the core waits to hear what it did. 'Nothing' when the
-- core failed.
nextCall :: FoundryCore -> IO Next
nextCall foundry = do
  next <- fromCore foundry (c_coreNext foundry.core) $ \case
    0 -> Call <$> getCall foundry
    _ -> pure RunOver
  case next of
    Just (Call _) -> writeIORef foundry.worker.asked (Just foundry.core)
    _ -> pure ()
  pure $ fromMaybe Broken next

-- | What the core says when it is asked for a call.
data Next
  = Call Tx
  | RunOver
    -- ^ It wants no more calls in this run, which can be shorter than a sequence
  | Broken
    -- ^ It failed, now or before

-- | The core now decides whether to keep the run.
endRun :: FoundryCore -> IO ()
endRun foundry = void $ fromCore foundry (c_coreEnd foundry.core 1) (const $ pure ())

numbersOf :: FoundryCore -> IO (Maybe CoreNumbers)
numbersOf foundry = fromCore foundry (c_coreStats foundry.core) $ const $
  CoreNumbers <$> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int

-- | Give the core a sequence of the corpus folder. The workers replay them all
-- together, before their own runs. The text says why the core cannot take it.
-- 'Nothing' is a file that cannot be read. The core numbers what it is given, so
-- it gets an empty sequence for each file that is not for it.
importSequence :: FoundryCore -> Maybe [Tx] -> IO (Either Text ())
importSequence foundry txs = do
  taken <- withWords (list putCall $ fold calls) $ \p n ->
    fromCore foundry (c_coreImport foundry.core p n) (const $ (== 1) <$> word64)
  pure $ if taken == Just True then Right () else Left whyNot
  where
  calls = onlyCalls foundry.gone =<< txs
  whyNot = case (txs, calls) of
    (Nothing, _) -> "it cannot be read"
    (_, Nothing) -> "it creates a contract"
    (_, Just []) -> "it has no calls"
    (_, Just some) -> case filter (not . possible) some of
      tx : _ -> "of a call that is not one of its own: " <> nameOf tx.call <> " from " <> T.pack (show tx.src)
      [] -> "it has " <> T.pack (show $ length some) <> " calls"
  possible tx = Set.member tx.src foundry.senders && Map.member (tx.dst, selectorOf $ calldataOf tx.call) foundry.functions
  nameOf = \case
    SolCall (name, args) -> encodeSig (name, abiValueType <$> args)
    other -> "calldata " <> T.pack (show $ ByteStringS $ BS.take 4 $ calldataOf other)

-- | This worker's part of something that the foundry workers divide.
shareOf :: FoundryCore -> [a] -> [a]
shareOf foundry things = [ thing | (n, thing) <- zip [0 ..] things, n `mod` count == number ]
  where (number, count) = foundry.place

-- | Ask the core, if it did not fail before. The first failure is reported.
fromCore :: FoundryCore -> (Ptr CSize -> IO (Ptr Word64)) -> (Word64 -> Reader a) -> IO (Maybe a)
fromCore foundry function continue = readIORef foundry.works >>= \case
  False -> pure Nothing
  True -> answer function continue >>= \case
    Right result -> pure (Just result)
    Left why -> do
      writeIORef foundry.works False
      foundry.report $ "The Foundry core failed, from now on this worker is like an echidna worker: " <> T.unpack why
      pure Nothing

-- | The core knows no transactions without a call. Their waits go to the next
-- call, and so do those of calls that are left out. 'Nothing' if a contract is created.
onlyCalls :: (Tx -> Bool) -> [Tx] -> Maybe [Tx]
onlyCalls leftOut = go (0, 0)
  where
    go _ [] = Just []
    go (time, blocks) (tx : rest) = case tx.call of
      NoCall -> go delay rest
      SolCreate _ -> Nothing
      _ | leftOut tx -> go delay rest
        | otherwise -> (tx { delay } :) <$> go (0, 0) rest
      where delay = (time + fst tx.delay, blocks + snd tx.delay)

-- * Calls

getCall :: FoundryCore -> Reader Tx
getCall foundry = do
  src <- getAddress
  dst <- getAddress
  value <- getNum
  time <- getNum
  blocks <- getNum
  gasprice <- getNum
  call <- decodeCall foundry.functions dst <$> getBytes
  pure Tx { call, src, dst, gas = foundry.gasOfCall, gasprice, value, delay = (time, blocks) }

putCall :: Tx -> Words
putCall tx = address tx.src . address tx.dst . num tx.value . num (fst tx.delay) . num (snd tx.delay)
  . num tx.gasprice . bytes (calldataOf tx.call)

calldataOf :: TxCall -> ByteString
calldataOf = \case
  SolCall (name, args) -> Echidna.abiCalldata (encodeSig (name, abiValueType <$> args)) (V.fromList args)
  SolCalldata calldata -> calldata
  _ -> ""

-- | The function and its arguments. The tests, the logical coverage and the
-- shrinker need them. Calldata that does not come out the same when it is
-- encoded again stays as it is.
decodeCall :: Functions -> Addr -> ByteString -> TxCall
decodeCall functions dst calldata = fromMaybe (SolCalldata calldata) $ do
  (name, types) <- Map.lookup (dst, selectorOf calldata) functions
  let encoded = BS.drop 4 calldata
  case runGetOrFail (getAbi $ AbiTupleType $ V.fromList types) (LBS.fromStrict encoded) of
    Right (_, _, args@(AbiTuple values)) | encodeAbiValue args == encoded -> Just $ SolCall (name, V.toList values)
    _ -> Nothing

-- * Lists of words, see "Echidna.Evm2.Words"

word :: Int -> Words
word n = (fromIntegral n :)

text :: Text -> Words
text = bytes . encodeUtf8

list :: (a -> Words) -> [a] -> Words
list one things = word (length things) . foldr ((.) . one) id things

-- | Read what a function of the core answers. Its first word says how it went,
-- with a 5 the core failed and a text says why.
answer :: (Ptr CSize -> IO (Ptr Word64)) -> (Word64 -> Reader a) -> IO (Either Text a)
answer function continue = alloca $ \len -> bracket (function len) (\out -> peek len >>= c_free out) $
  evalStateT $ word64 >>= \case
    5 -> Left . decodeUtf8Lenient <$> getBytes
    went -> Right <$> continue went
