{-# LANGUAGE GADTs #-}

-- | Fuzz workers whose calls are chosen by the invariant fuzzer of Foundry. That
-- is Rust code, the core, one for each such worker (@evm2/src/cores.rs@ says how
-- it is used). Here it gets what it needs to know after setUp, and its calls
-- become 'Tx'. They then run like those of any other worker, with the same
-- coverage, tests, corpus files and shrinking. What a call did is told to the
-- core in Rust, where the call runs, see 'Echidna.Evm2.callEvm2'.
module Echidna.Foundry
  ( FoundryCore(..)
  , Pace(..)
  , Cost(..)
  , shortest
  , withCore
  , beginRun
  , nextCall
  , Start(..)
  , SavedState(..)
  , afterCall
  , atEnd
  , clockForAgain
  , timeLeft
  , endRun
  , importSequence
  , shareOf
  , numbersOf
  , fromCore
  , getCallAs
  -- * For the tests
  , functionsOf
  , Targets(..)
  , targetsOf
  , decodeCall
  , decodeExact
  , calldataOf
  , onlyCalls
  , longer
  , usesSavedStates
  ) where

import Control.Concurrent.MVar (newMVar)
import Control.DeepSeq (force)
import Control.Exception (bracket, evaluate, fromException, throwIO)
import UnliftIO.Exception (catchAny)
import Control.Monad (foldM, forM, forM_, join, unless, void, when)
import Control.Monad.Reader (runReaderT)
import Control.Monad.State.Strict (evalStateT)
import Data.Binary.Get (runGet, runGetOrFail)
import Data.Bits (shiftR)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Foldable (find, fold, toList)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Functor ((<&>))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (partition, sort)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, fromMaybe, isJust, listToMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient)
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
import Echidna.Evm2 (Evm2Error, checkAnswer, startWorker)
import Echidna.Evm2.Foreign
import Echidna.Evm2.Words
import Echidna.Exec (asReverted, execTxOrThrow)
import Echidna.Minimize.Replay (compactVM, execFastObserving, newQueriesWithFFI, privateEnv)
import Echidna.SourceAnalysis.Literals (Literals(..), ProjectCode(..), describeCode)
import Echidna.Solidity (isFoundryTest)
import Echidna.SourceMapping (lookupUsingCodehash)
import Echidna.SymExec.Symbolic (forceWord)
import Echidna.Transaction (callableContracts)
import Echidna.Types.Campaign (CampaignConf(..), CoreNumbers(..), getNFuzzWorkers)
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (DictionaryLimits(..), CoreKind(..), HowMany(..), coreOf, kindsIn, placeOf)
import Echidna.Types.Evm2 (Evm2(..), Advice(..), Core, Shared(..), Worker(..), noAdvice)
import Echidna.Types.Signature (ContractA, SolSignature, isEntryPoint, isInvariant)
import Echidna.Types.Solidity (Filter(..), SolConf(..))
import Echidna.Types.SavedState (SavedState(..), ofNoPool)
import Echidna.Types.Test (EchidnaTest(..), FailsOn(..), TestType(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), basicTx)
import Echidna.Types.Worker (CampaignEvent(..), WorkerEvent(..), WorkerType(..))
import Echidna.Types.World (World(..))
import Echidna.Worker (pushCampaignEvent)

data FoundryCore = FoundryCore
  { core      :: Ptr Core
  , worker    :: Worker
    -- ^ The machine in which the calls run
  , functions :: Functions
    -- ^ All that echidna workers call, for the start files have calls of these too
  , targets   :: Functions
    -- ^ Those that the core may choose
  , place     :: (Int, Int)
    -- ^ Its number among the foundry workers, and how many these are
  , senders   :: Set Addr
  , gone      :: Tx -> Bool
    -- ^ Is it a call of a function that the contract no longer has? In a corpus
    -- of an older version there are many. They do nothing but revert.
  , gasOfCall :: Word64
  , works     :: IORef Bool
    -- ^ Until it fails
  , shared    :: Shared
  , runIsOpen :: IORef Bool
    -- ^ In Rust a run waits for the next batch, see "Echidna.FoundryRuns"
  , pace      :: IORef Pace
  , playAhead :: [Tx] -> IO SavedState
    -- ^ Make these calls of the core after setUp, for a run that begins at a state that
    -- is not here. The core knows nothing of 'Clock.passed' in them, so that is added
  , saved     :: IORef (IntMap SavedState)
    -- ^ The states that the core may begin a run at, by its numbers. Their calls are
    -- without those that reverted
  , sofar     :: IORef ([Tx], (W256, W256))
    -- ^ The calls that led to where the run is now, as in 'SavedState', and
    -- how long it waited since the last of them
  , clock     :: Maybe Clock
    -- ^ With 'foundryKeepsTimeOfReverts'
  , report    :: String -> IO ()
  }

-- | What a call costs a worker when Rust plays the whole runs, those that are played
-- again included, and when each call is made here. The worker takes the cheaper way,
-- see 'cheaperInRust': where most runs find something, or where a call takes long
-- anyway, that is not always Rust.
data Pace = Pace
  { inRust   :: Cost
  , here     :: Cost
  , left     :: Int -- ^ So many turns until the other way is tried
  , patience :: Int -- ^ and so many the next time
  }

-- | The later calls count more.
data Cost = Cost { seconds :: Double, calls :: Double }

-- | The least number of turns between two tries of the other way.
shortest :: Int
shortest = 10

-- | In Foundry the time and block that a call sets outlive its revert. Here nothing
-- does, so they become part of the wait before the next call. So they are in the
-- sequence itself, and every replay of it, in hevm too, comes to the same.
data Clock = Clock
  { ended     :: IORef (Maybe (W256, W256))
    -- ^ Time and block at the end of the last call, before its revert was undone.
    -- Nothing when hevm could not run it
  , passed    :: IORef (W256, W256)
    -- ^ How far a reverted call was ahead: the next call waits so much longer
  , replaying :: IORef Bool
    -- ^ The waits of a start file have it already
  , limits    :: (W256, W256)
    -- ^ The longest wait that a core chooses
  , wentBack  :: IORef Int
    -- ^ How many reverted calls ended earlier than they began. A wait cannot do that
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
  let place = placeAndCount env number
      report = pushCampaignEvent env . WorkerEvent number FuzzWorker . Log
  let start = settings env number seed
        . list address (toList env.world.senders)
        . list target targets.chosen
        . literals env.projectCode.literals
        . typesOf env.cfg.campaignConf env.projectCode
  core <- withWords start (\p n -> answer (c_coreNew shared.base p n) (const word64)) >>= \case
    Right pointer -> pure $ intPtrToPtr $ fromIntegral pointer
    Left why -> throwIO $ userError $ "the Foundry core cannot start: " <> T.unpack why
  runIsOpen <- newIORef False
  pace <- newIORef Pace { inRust = Cost 0 0, here = Cost 0 0, left = shortest, patience = shortest }
  works <- newIORef True
  saved <- newIORef mempty
  sofar <- newIORef ([], (0, 0))
  clock <- if env.cfg.campaignConf.foundryKeepsTimeOfReverts
    then Just <$> (Clock <$> newIORef Nothing <*> newIORef (0, 0) <*> newIORef False
      <*> pure (env.cfg.txConf.maxTimeDelay, env.cfg.txConf.maxBlockDelay) <*> newIORef 0)
    else pure Nothing
  whole <- Map.fromList . catMaybes <$> traverse (functionsWithoutFallback env vm . fst) targets.callable
  tests <- traverse readIORef env.testRefs
  let invariants = [ name | EchidnaTest { testType = AssertionTest how signature@(name, _) _ } <- tests, how /= OnRevertOrFalse, signature `Set.member` env.world.invariants ]
      names = T.unpack . T.intercalate ", " . sort
      often = case env.cfg.campaignConf.foundryCheckInterval of { 0 -> "every sequence"; 1 -> "every call"; n -> "every " <> show n <> " calls" }
  -- who misses a failure looks here first
  when (fst place == 0) $ do
    report $ "Foundry workers use " <> describeCode env.projectCode
    unless (null targets.leftOut) $ report $ "Foundry workers do not call, as in forge: " <> names targets.leftOut
    report $ "Foundry workers ask after " <> often <> ": " <> if null invariants then "nothing" else names invariants
    unless (null targets.writes) $ report $ "What these write is thrown away by foundry workers, as in forge. "
      <> "A check that remembers a value there needs an echidna worker: " <> names targets.writes
  -- a machine of its own: with one for all workers each would wait for the others, and
  -- send it the whole state again for every call
  machine <- newMVar =<< newIORef Nothing
  let playAhead txs = do
        private <- privateEnv env
        queries <- newQueriesWithFFI
        ended <- newIORef Nothing
        let play (state, led, kept) tx' = do
              let tx = waitsLonger kept tx'
              writeIORef ended Nothing
              (result, after) <- make state tx
              kept' <- if isJust clock then timeKept result after <$> readIORef ended else pure (0, 0)
              pure (after, withCall tx result led, kept')
            -- One of these calls can be one that hevm cannot run. It reverted when it was made.
            -- An error of the engine says nothing about the call
            make state tx = execFastObserving ((\evm2 -> (evm2 :: Evm2) { replayer = machine }) <$> env.evm2) private queries
              (writeIORef ended . Just . timeOf) state tx `catchAny` \e -> case fromException e of
                Just broken -> throwIO (broken :: Evm2Error)
                Nothing -> asReverted state tx
            waitsLonger kept tx = maybe tx (\c -> waitLonger c kept tx) clock
        (end, (calls, _), _) <- foldM play (vm, ([], (0, 0)), (0, 0)) txs
        let !state = compactVM end
        pure $ ofNoPool state calls
  pure FoundryCore
    { core, worker, shared, works, runIsOpen, pace, playAhead, saved, sofar, clock
    , functions = functionsOf targets.callable
    , targets = functionsOf [contract | (contract, _) <- targets.chosen]
    , place
    , senders = env.world.senders
    , gone = \tx -> maybe False (Set.notMember $ selectorOf $ calldataOf tx.call) (Map.lookup tx.dst whole)
        && BS.length (calldataOf tx.call) >= 4
    , gasOfCall = env.cfg.txConf.txGas
    , report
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
  word place . word count . num (fromIntegral seed) . word conf.seqLen
  . limit 32 txConf.maxTimeDelay . limit 32 txConf.maxBlockDelay
  . (1 :) . num txConf.maxValue
  . limit 64 txConf.maxGasprice
  . optional word dictionary.values . optional word dictionary.addresses . optional word dictionary.literals
  . flag (usesSavedStates conf.foundrySavedStates count place) . no . no -- calls between contracts, rejected calls
  . word 0                      -- values to make as large as possible
  where
    txConf = env.cfg.txConf
    conf = env.cfg.campaignConf
    dictionary = conf.foundryDictionary
    (place, count) = placeAndCount env number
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
  (result, _) <- runReaderT (execTxOrThrow vm probe) env
  pure $ case (source, result) of
    (Just _, VMFailure (Revert (ConcreteBuf ""))) -> Just (addr, own)
    _ -> Nothing
  where head' = NE.head . NE.fromList

selectorOf :: ByteString -> FunctionSelector
selectorOf = FunctionSelector . BS.foldl' (\n b -> n * 256 + fromIntegral b) 0 . BS.take 4

-- | Whether this one of so many foundry workers begins runs at saved states, if so
-- many of them shall. They are spread evenly, and the first worker is always among
-- them. It is the one that looks at compared values. With four workers and two that
-- use states, the last one is not: it makes more new sequences than the others.
usesSavedStates :: HowMany -> Int -> Int -> Bool
usesSavedStates howMany count place = wanted >= count || place * wanted `mod` count < wanted
  where
  wanted = case howMany of
    SoManyWorkers n -> n
    ShareOfWorkers share -> ceiling $ share * fromIntegral count

-- | The number of a foundry worker among those of its kind, and how many there are.
placeAndCount :: Env -> Int -> (Int, Int)
placeAndCount env number = (placeOf conf.cores number, length ofKind)
  where
    ofKind = [w | w <- [0 .. getNFuzzWorkers conf - 1], coreOf conf.cores w == Foundry]
    conf = env.cfg.campaignConf

-- | What there is to call.
data Targets = Targets
  { callable :: [ContractA]
    -- ^ What an echidna worker calls, without the fallback function: it has no signature
  , chosen   :: [(ContractA, [Text])]
    -- ^ What a foundry worker calls of it, with its functions and events as Solidity writes them
  , leftOut  :: [Text]
    -- ^ The names of the others
  , writes   :: [Text]
    -- ^ The invariants that can write. Nothing is kept of that after the question
  }

targetsOf :: Env -> VM Concrete -> IO Targets
targetsOf env vm = do
  all' <- callableContracts env env.world.highSignatureMap vm.env.contracts
  let callable = [ (addr, NE.fromList rest) | (addr, signatures) <- all', let rest = NE.filter (/= fallback) signatures, not (null rest) ]
  contracts <- forM callable $ \(addr, signatures) -> do
    (_, source) <- lookupUsingCodehash env.codehashMap (vm.env.contracts Map.! LitAddr addr) env.dapp (snd <$> env.dapp.solcByHash)
    let (views, others) = partition (onlyReads source) $ filter (mayCall source) $ toList signatures
        writes = [ name | signature@(name, _) <- toList signatures, signature `Set.member` env.world.invariants
                 , isJust (methodOf source signature), not (onlyReads source signature) ]
    pure (addr, source, views, others, writes)
  let nothingElse = and [ null others | (_, _, _, others, _) <- contracts ]
      used = [ (addr, source, functions) | (addr, source, views, others, _) <- contracts
             , let functions = if withViews || nothingElse then views <> others else others, not (null functions) ]
      calls = Set.fromList [ (addr, signature) | (addr, _, signatures) <- used, signature <- signatures ]
  when (null used) $ throwIO $ userError "there is no function that a foundry worker may call, see callTestFunctions in the config"
  pure Targets
    { callable
    , chosen = [ ((addr, NE.fromList signatures), declarations env.projectCode source signatures) | (addr, source, signatures) <- used ]
    , leftOut = [ name | (addr, signatures) <- callable, signature@(name, _) <- toList signatures, (addr, signature) `Set.notMember` calls ]
    , writes = concat [ names | (_, _, _, _, names) <- contracts ]
    }
  where
  conf = env.cfg.campaignConf
  withViews = listed || fromMaybe (all (== Foundry) $ kindsIn conf.cores) conf.foundryCallsViews
  -- With a list the suite says itself what to call, and only that is callable.
  listed = case env.cfg.solConf.methodFilter of { Whitelist _ -> True; Blacklist _ -> False }
  mayCall source signature = not (isInvariant (any isFoundryTest source) signature)
    && (listed || isEntryPoint conf.callTestFunctions signature)

-- | Whether it cannot change the state. Foundry never calls such a function
-- (crates/evm/evm/src/executors/invariant/mod.rs, @select_selectors@). Here an
-- assertion may stand in any, so they are called when no echidna worker does it.
onlyReads :: Maybe SolcContract -> SolSignature -> Bool
onlyReads source signature = any ((`elem` [Pure, View]) . (.mutability)) $ methodOf source signature

-- | Not by the selector: hevm's is wrong when an argument is a struct.
methodOf :: Maybe SolcContract -> SolSignature -> Maybe Method
methodOf source signature = find (\m -> (m.name, snd <$> m.inputs) == signature) $ foldMap (Map.elems . (.abiMap)) source

-- | These functions and the events of the contract. The core learns values from
-- results and events, and needs their types for that. Without the source only
-- the arguments are known.
declarations :: ProjectCode -> Maybe SolcContract -> [SolSignature] -> [Text]
declarations code source signatures = (function <$> signatures) <> foldMap (map event . Map.elems . (.eventMap)) source
  where
    function signature = fromMaybe (written signature) $ Map.lookup signature takesEnum
    takesEnum = fold $ source >>= \contract -> Map.lookup contract.contractName code.withEnums
    written signature = "function " <> encodeSig signature <> foldMap end (methodOf source signature)
    end m = (if m.mutability == Payable then " payable" else "")
      <> (if null m.output then "" else " returns " <> inBrackets (abiTypeSolidity . snd <$> m.output))
    event (Event name anonymity arguments) = "event " <> name <> inBrackets (argument <$> arguments)
      <> (if anonymity == Anonymous then " anonymous" else "")
    argument (_, type', indexed) = abiTypeSolidity type' <> (if indexed == Indexed then " indexed" else "")
    inBrackets types = "(" <> T.intercalate "," types <> ")"

target :: (ContractA, [Text]) -> Words
target ((addr, _), declared) = address addr . text (T.pack $ show addr) . list text declared

-- | The numbers, strings and bytes of the source. The core finds the types they fit.
literals :: Literals -> Words
literals found =
  list (num . fromInteger) (Set.toList found.numbers)
  . list bytes (Set.toList found.strings)
  . list bytes (Set.toList found.byteStrings)

-- | What follows the literals: whether they pass on their finds, the constants with a
-- type, and the enums.
typesOf :: CampaignConf -> ProjectCode -> Words
typesOf conf code = flag conf.foundrySharesFinds
  . list (\(kind, value) -> text kind . num (fromInteger value)) (Set.toList code.literals.constants)
  . list (\(name, size) -> bytes name . word size) (Set.toList code.enums)

functionsOf :: [ContractA] -> Functions
functionsOf contracts = Map.fromList
  [ ((addr, hashSig $ encodeSig signature), signature) | (addr, signatures) <- contracts, signature <- toList signatures ]

-- * Runs. One is a sequence that starts from the state after setUp, or from one
-- that an earlier run left.

-- | How a run begins.
data Start = Start
  { from :: Maybe SavedState
    -- ^ Without one it is the state after setUp
  , file :: Maybe Int
    -- ^ The file of the start corpus that this run replays: how many files the
    -- core was given before it
  }

-- | 'Nothing' when the core failed, now or earlier: then the worker has to find its
-- calls without it.
beginRun :: FoundryCore -> IO (Maybe Start)
beginRun foundry = do
  begun <- fromCore foundry (c_coreBegin foundry.core) $ const $ do
    number <- listToMaybe <$> times int
    before <- times $ getCall foundry
    (number, before,) . listToMaybe <$> times int
  states <- readIORef foundry.saved
  forM begun $ \(number, before, file) -> do
    from <- forM number $ \n -> case IntMap.lookup n states of
      Just state -> pure state
      Nothing -> do
        state <- foundry.playAhead before
        state <$ modifyIORef' foundry.saved (IntMap.insert n state)
    writeIORef foundry.sofar (foldMap (.calls) from, (0, 0))
    forM_ foundry.clock $ \clock -> do
      writeIORef clock.passed (0, 0)
      writeIORef clock.replaying (isJust file)
    pure Start { from, file }

-- | The next call of the run. It has to run right after this, in the machine of
-- its worker or in hevm: the core waits to hear what it did. 'Nothing' when the
-- core wants no more calls in this run, or failed.
nextCall :: FoundryCore -> IO (Maybe Tx)
nextCall foundry = do
  next <- fromCore foundry (c_coreNext foundry.core) $ \case
    0 -> Just <$> getChosen foundry
    _ -> pure Nothing
  forM (join next) $ \(tx, calldata) -> do
    writeIORef foundry.worker.asked (Just (foundry.core, calldata))
    case foundry.clock of
      Nothing -> pure tx
      Just clock -> do
        kept <- atomicModifyIORef' clock.passed ((0, 0),)
        pure $ waitLonger clock kept tx

-- | A call after one that reverted this much time and so many blocks ahead.
waitLonger :: Clock -> (W256, W256) -> Tx -> Tx
waitLonger clock (time, blocks) tx =
  tx { delay = (longer (fst clock.limits) time (fst tx.delay), longer (snd clock.limits) blocks (snd tx.delay)) }

-- | A wait with the time that passed in a reverted call. A wait over the limit is
-- from a sequence that was kept with such time in it, and does not get it again:
-- otherwise it would grow each time that a change of the sequence is kept.
longer :: W256 -> W256 -> W256 -> W256
longer limit time wait = if wait > limit then wait else wait + time

-- | What has to see the state at the end of a call.
atEnd :: FoundryCore -> Maybe (VM Concrete -> IO ())
atEnd foundry = foundry.clock <&> \clock vm -> writeIORef clock.ended (Just (timeOf vm))

timeOf :: VM Concrete -> (W256, W256)
timeOf vm = (forceWord vm.block.timestamp, forceWord vm.block.number)

-- | After a reverted call the state has the time at which the call began. A call
-- that @vm.assume@ rejected leaves nothing.
keepTime :: FoundryCore -> (VMResult Concrete, VM Concrete) -> IO ()
keepTime foundry (result, vm) = forM_ foundry.clock $ \clock -> do
  replaying <- readIORef clock.replaying
  ended <- readIORef clock.ended
  writeIORef clock.ended Nothing
  writeIORef clock.passed $ if replaying then (0, 0) else timeKept result vm ended
  case (result, ended) of
    (VMFailure why, Just (time, block)) | not replaying, not (isRejected why), time < fst (timeOf vm) || block < snd (timeOf vm) -> do
      n <- atomicModifyIORef' clock.wentBack $ \n -> (n + 1, n + 1)
      when (n `elem` takeWhile (<= n) (iterate (* 10) 1)) $ foundry.report $
        "a call set the clock back and reverted (" <> show n <> "), the next call does not begin so early"
    _ -> pure ()

-- | What the last call left for the next one, see 'Clock'.
timeLeft :: FoundryCore -> IO (W256, W256)
timeLeft foundry = maybe (pure (0, 0)) (readIORef . (.passed)) foundry.clock

-- | How far ahead a call was when it reverted: the state after it, and the time and
-- block at its end, if they are known.
timeKept :: VMResult Concrete -> VM Concrete -> Maybe (W256, W256) -> (W256, W256)
timeKept result vm ended = case (result, ended) of
  (VMFailure why, Just (time, block)) | not (isRejected why) -> (ahead time (fst $ timeOf vm), ahead block (snd $ timeOf vm))
  _ -> (0, 0)
  where ahead now begin = if now > begin then now - begin else 0

isRejected :: EvmError -> Bool
isRejected = \case AssumeCheatFailed -> True; _ -> False

-- | A run that Rust played is about to be played again, and none of its calls comes from
-- 'nextCall': their waits have the time of reverted calls already.
clockForAgain :: FoundryCore -> IO ()
clockForAgain foundry = forM_ foundry.clock $ \clock -> do
  writeIORef clock.passed (0, 0)
  writeIORef clock.replaying False

-- | Keep the state after a call if the core wants to begin later runs there, and
-- let go of those that it does not need any more. A reverted call leaves nothing
-- but the time it waited, which goes to the next one.
afterCall :: FoundryCore -> Tx -> (VMResult Concrete, VM Concrete) -> IO ()
afterCall foundry tx (result, vm) = do
  keepTime foundry (result, vm)
  modifyIORef' foundry.sofar $ withCall tx result
  (calls, _) <- readIORef foundry.sofar
  Advice { keepAs, forget } <- readIORef foundry.worker.advice
  writeIORef foundry.worker.advice noAdvice
  forM_ keepAs $ \number -> do
    let !state = compactVM vm
    modifyIORef' foundry.saved $ IntMap.insert number $! ofNoPool state calls
  unless (null forget) $ modifyIORef' foundry.saved $ \states -> foldr IntMap.delete states forget

-- | The calls that lead to a state, the last one first, and how long it is since
-- then, after one more call. One that reverted is left out.
withCall :: Tx -> VMResult Concrete -> ([Tx], (W256, W256)) -> ([Tx], (W256, W256))
withCall tx result (calls, (time, blocks)) = case result of
  VMFailure _ -> (calls, delay)
  _ -> (tx { delay } : calls, (0, 0))
  where delay = (time + fst tx.delay, blocks + snd tx.delay)

-- | The core now decides whether to keep the run.
endRun :: FoundryCore -> IO ()
endRun foundry = void $ fromCore foundry (c_coreEnd foundry.core 1) (const $ pure ())

numbersOf :: FoundryCore -> IO (Maybe CoreNumbers)
numbersOf foundry =
  fromCore foundry (c_coreStats foundry.core) $ const $
    CoreNumbers <$> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int <*> int

-- | Give the core a sequence of the corpus folder. The workers replay them all
-- together, before their own runs. The text says why the core cannot take it.
-- 'Nothing' is a file that cannot be read. The core numbers what it is given, so
-- it gets an empty sequence for each file that is not for it.
importSequence :: FoundryCore -> Maybe [Tx] -> IO (Either Text ())
importSequence foundry txs = do
  taken <- withWords (list putCall $ fold calls) $ \p n ->
    fromCore foundry (c_coreImport foundry.core p n) (const $ (== 1) <$> word64)
  -- evaluated, or every answer would keep its sequence until the last file is read
  if taken == Just True then pure (Right ()) else Left <$> evaluate (force whyNot)
  where
  calls = onlyCalls foundry.gone =<< txs
  whyNot = case (txs, calls) of
    (Nothing, _) -> "it cannot be read"
    (_, Nothing) -> "it creates a contract"
    (_, Just []) -> "it has no calls"
    (_, Just some) -> case filter (not . possible) some of
      tx : _ -> "of a call that is not one of its own: " <> nameOf tx.call <> " from " <> T.pack (show tx.src)
      [] -> "it has " <> T.pack (show $ length some) <> " calls"
  possible tx = Set.member tx.src foundry.senders && Map.member (tx.dst, selectorOf $ calldataOf tx.call) foundry.targets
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
      writeIORef foundry.saved mempty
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
getCall foundry = fst <$> getCallAs foundry (pure False)

-- | The next call and its calldata. Here the core also says whether that is the
-- exact encoding of arguments of the function.
getChosen :: FoundryCore -> Reader (Tx, ByteString)
getChosen foundry = getCallAs foundry ((== 1) <$> word64)

getCallAs :: FoundryCore -> Reader Bool -> Reader (Tx, ByteString)
getCallAs foundry isExact = do
  src <- getAddress
  dst <- getAddress
  value <- getNum
  time <- getNum
  blocks <- getNum
  gasprice <- getNum
  calldata <- getBytes
  exact <- isExact
  let call = case Map.lookup (dst, selectorOf calldata) foundry.functions of
        Just (name, types) | exact -> SolCall (name, decodeExact types $ BS.drop 4 calldata)
        _ -> decodeCall foundry.functions dst calldata
  pure (Tx { call, src, dst, gas = foundry.gasOfCall, gasprice, value, delay = (time, blocks) }, calldata)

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

-- | The arguments in calldata that the core calls an exact encoding of these
-- types. Each one is decoded when somebody looks at it, for most calls nobody
-- does.
decodeExact :: [AbiType] -> ByteString -> [AbiValue]
decodeExact types encoded = zipWith argument types (scanl (+) 0 $ headSize <$> types)
  where
  -- a dynamic one stands behind the others, and an offset in its place
  headSize type' = if isDynamic type' then 32 else staticSize type'
  argument type' at = decode type' $ if isDynamic type' then offset else at
    where offset = BS.foldl' (\n byte -> n * 256 + fromIntegral byte) 0 $ BS.take 32 $ BS.drop at encoded
  decode type' at = runGet (getAbi type') $ LBS.fromStrict $ BS.drop at encoded
  isDynamic type' = abiKind type' == Dynamic
  staticSize = \case
    AbiArrayType n type' -> n * staticSize type'
    AbiTupleType fields -> sum (staticSize <$> fields)
    _ -> 32

-- | Read what a function of the core answers. Its first word says how it went,
-- with a 5 the core failed and a text says why. A core or machine that cannot be used is
-- an error, see 'checkAnswer'.
answer :: (Ptr CSize -> IO (Ptr Word64)) -> (Word64 -> Reader a) -> IO (Either Text a)
answer function continue = alloca $ \len -> bracket (function len) (\out -> peek len >>= c_free out) $
  \out -> (peek out >>= checkAnswer) >> evalStateT (word64 >>= \case
    5 -> Left . decodeUtf8Lenient <$> getBytes
    went -> Right <$> continue went) out
