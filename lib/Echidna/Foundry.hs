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
  , numbersOf
  -- * For the tests
  , functionsOf
  , targetsOf
  , decodeCall
  , calldataOf
  , withoutWaits
  ) where

import Control.Exception (bracket, throwIO)
import Control.Monad (forM, void)
import Control.Monad.State.Strict (evalStateT)
import Data.Binary.Get (runGetOrFail)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (toList)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Vector qualified as V
import Data.Word (Word64)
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
import Echidna.SourceAnalysis.Literals (Literals(..))
import Echidna.SourceMapping (lookupUsingCodehash)
import Echidna.Transaction (callableContracts)
import Echidna.Types.Campaign (CampaignConf(..), CoreNumbers(..), getNFuzzWorkers)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(..), coreOf)
import Echidna.Types.Evm2 (Core, Shared(..), Worker(..))
import Echidna.Types.Signature (ContractA, SolSignature)
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..))
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerType(..))
import Echidna.Types.World (World(..))
import Echidna.Worker (pushCampaignEvent)

data FoundryCore = FoundryCore
  { core      :: Ptr Core
  , worker    :: Worker
    -- ^ The machine in which the calls run
  , functions :: Functions
  , senders   :: Set Addr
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
  pure FoundryCore
    { core, worker, works
    , functions = functionsOf [contract | (contract, _) <- targets]
    , senders = env.world.senders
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
  word number' . word (length foundryWorkers) . num (fromIntegral seed) . word env.cfg.campaignConf.seqLen
  . limit 32 txConf.maxTimeDelay . limit 32 txConf.maxBlockDelay
  . (1 :) . num txConf.maxValue
  . limit 64 txConf.maxGasprice
  . nothing . nothing . nothing -- how much the dictionary holds: Foundry's limits
  . no . no . no                -- saved states, calls between contracts, rejected calls
  . word 0                      -- values to make as large as possible
  where
    txConf = env.cfg.txConf
    foundryWorkers = [w | w <- [0 .. getNFuzzWorkers env.cfg.campaignConf - 1], coreOf env.cfg.campaignConf.cores w == Foundry]
    number' = length $ takeWhile (< number) foundryWorkers
    nothing = word 0
    no = word 0
    -- a limit of 0 is that there is none of it: no waits, no gas price
    limit :: Int -> W256 -> Words
    limit bits n | n == 0 = nothing
                 | otherwise = (1 :) . (fromIntegral (min n (2 ^ bits - 1)) :)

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

-- | 'False' when the core failed, now or earlier: then the worker has to find its
-- calls without it.
beginRun :: FoundryCore -> IO Bool
beginRun foundry = isJust <$> fromCore foundry (c_coreBegin foundry.core) (const $ pure ())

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
  CoreNumbers <$> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int

-- | Give the core a sequence of the corpus folder, which is then the next run,
-- of so many calls. 'Nothing' if it cannot be one: it is empty, too long, or has
-- a call that the core does not make.
importSequence :: FoundryCore -> [Tx] -> IO (Maybe Int)
importSequence foundry txs = case withoutWaits txs of
  Just calls | all possible calls -> withWords (list putCall calls) $ \p n -> do
    taken <- fromCore foundry (c_coreImport foundry.core p n) (const word64)
    pure $ if taken == Just 1 then Just (length calls) else Nothing
  _ -> pure Nothing
  where
    possible tx = Set.member tx.src foundry.senders && isFunction (decodeCall foundry.functions tx.dst $ calldataOf tx.call)
    isFunction = \case { SolCall _ -> True; _ -> False }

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

-- | The core has no waits without a call, so each goes to the call after it. It
-- has no calls that create a contract either.
withoutWaits :: [Tx] -> Maybe [Tx]
withoutWaits = go (0, 0)
  where
    go _ [] = Just []
    go (time, blocks) (tx : rest) = case tx.call of
      NoCall -> go delay rest
      SolCreate _ -> Nothing
      _ -> (tx { delay } :) <$> go (0, 0) rest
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
  let (first, encoded) = BS.splitAt 4 calldata
      selectorOf = BS.foldl' (\n b -> n * 256 + fromIntegral b) 0
  (name, types) <- Map.lookup (dst, FunctionSelector $ selectorOf first) functions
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
