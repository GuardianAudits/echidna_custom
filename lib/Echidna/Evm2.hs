{-# LANGUAGE GADTs #-}

-- | Runs calls in evm2, a fast EVM written in Rust (see @evm2/@), in place of
-- hevm. The 'VM' stays the truth: a call starts from its contracts, and what
-- the call changed is written back into them. Whatever evm2 cannot do exactly
-- as hevm does it, it refuses, and the caller runs that call in hevm.
module Echidna.Evm2
  ( Evm2
  , newEvm2
  , checkWireVersion
  , startWorker
  , resetWorkerMachine
  , dropMachine
  , callEvm2
  -- * When the library cannot go on
  , Evm2Error(..)
  , checkAnswer
  , checkStatus
  , evm2Selftest
  , evm2Allocator
  , NoAnswer(..)
  , MissingKey(..)
  , untilKnown
  , writtenBy
  , touchedBy
  , slotWritesBy
  , slotWritesWithPrevBy
  , slotBefore
  -- * For the runs that a foundry worker plays in Rust
  , blockWords
  , forgetState
  , settle
  , startAgain
  , takeCounts
  , takeCountsAnd
  , getMissing
  , Change
  , getChange
  , applyChange
  , noteMany
  , noteDifferent
  -- * More engines and questions
  , withReplayer
  , workerOf
  , replayEvm2
  , askEvm2
  , askAll
  , countsIn
  , judgeIn
  , Judging
  , newJudging
  , judgeAfresh
  , isNewTo
  , judgedBy
  , entryLike
  , handInCounts
  , sameOutcome
  , tellResult
  , noteRefused
  , noteCompared
  , noteGas
  , noteCause
  , noteChecked
  , noteTotals
  , revertedTo
  , countNote
  , callName
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.MVar (modifyMVar, newMVar, readMVar, withMVar)
import Control.Exception (Exception(..), catch, mask_, onException, throw, throwIO, try)
import Control.Monad (forM, forM_, replicateM_, unless, void, when)
import Control.Monad.State.Strict (evalStateT, execStateT, lift)
import Data.Bits (bit, testBit)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Either (fromRight, isRight)
import Data.IntMap.Strict qualified as IntMap
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.Foldable (foldl', toList)
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Merge.Strict qualified as Merge
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Primitive.PrimArray (readPrimArray, writePrimArray)
import Data.Primitive.PrimVar (newPrimVar, fetchAddInt)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.Vector qualified as V
import Data.Word (Word64)
import Foreign (Ptr, alloca, nullPtr, peek)
import Foreign.C.Types (CSize)
import System.IO (hPutStrLn, stderr)
import Optics.Core

import EVM (initialContract)
import EVM.Fetch qualified
import EVM.Types hiding (Env)

import Echidna.Coverage.HitCounts (slotEntryFor)
import Echidna.Events (emptyEvents)
import Echidna.Evm2.Foreign
import Echidna.Evm2.Protocol
import Echidna.Evm2.Words
import Echidna.Onchain (safeFetchContractFrom, safeFetchSlotFrom)
import Echidna.SymExec.Symbolic (forceAddr, forceBuf, forceWord)
import Echidna.Transaction (hasSelfdestructed, setupTxAs)
import Echidna.Types (emptyAccount)
import Echidna.Types.Campaign (CampaignConf(..), getNFuzzWorkers, rulesFor)
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Core (CoreKind(..), NewRule(..), Rules(..), coreOf, isMedusish, kindsIn)
import Echidna.Types.Coverage (CovEntry(..), CovSlot(..), SlotEntry(..), copyCovEntry, newCovEntryLike, recordEdge)
import Echidna.Types.Coverage.Atomic (fetchOrPrimArray, ptrEq)
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2
import Echidna.Types.Tx (Tx(..), TxCall(..), TxResult(Stop), getResult)

type Contracts = Map (Expr EAddr) Contract

-- | A call of the library that did not do what it should, and nothing here can make good.
-- A worker that gets one is started again with a new machine, see 'Echidna.UI.runSupervised'.
data Evm2Error
  = Evm2DeadMachine
    -- ^ The machine broke off and the library could not replace it
  | Evm2ConcurrentUse String
    -- ^ A mistake here: each machine and each core is for one thread at a time
  | Evm2CallFailed String
  deriving (Show, Eq)

instance Exception Evm2Error where
  displayException = \case
    Evm2DeadMachine -> "evm2: the machine broke off and could not be replaced"
    Evm2ConcurrentUse why -> why
    Evm2CallFailed why -> why

-- | The first word of an answer, as all functions of the library use it: 'ansDead' and
-- 'ansBusy' are errors. What the others mean says each function.
checkAnswer :: Word64 -> IO ()
checkAnswer code
  | code == ansDead = throwIO Evm2DeadMachine
  | code == ansBusy = throwIO $ Evm2ConcurrentUse "evm2: two threads use one machine"
  | otherwise = pure ()

-- | What a function returned that has no answer but whether it worked. The text is its name.
checkStatus :: String -> Word64 -> IO ()
checkStatus name status
  | status == statusOk = pure ()
  | status == ansDead = throwIO Evm2DeadMachine
  | status == ansBusy = throwIO $ Evm2ConcurrentUse $ "evm2: two threads use one machine in " <> name
  | otherwise = throwIO $ Evm2CallFailed $ "evm2: " <> name <> " failed (status " <> show status <> ")"

-- | 'checkAnswer' for an answer that nobody has read yet. It is given back before the error.
checkFirst :: Ptr Word64 -> CSize -> IO ()
checkFirst out size = do
  code <- peek out
  when (code == ansDead || code == ansBusy) $ c_free out size
  checkAnswer code

-- | An answer that the function does not have, so the two sides do not fit together.
unknownAnswer :: Word64 -> IO a
unknownAnswer code = throwIO $ Evm2CallFailed $ "evm2: unknown answer " <> show code

-- | Whether this program catches a panic of the library, and both have the same 'wireVersion'.
-- Without the first each panic ends the process. 'False' in a build without the engine.
evm2Selftest :: IO Bool
evm2Selftest
  | available = (\caught version -> caught == 1 && version == wireVersion) <$> c_selftest <*> c_wireVersion
  | otherwise = pure False

-- | Name of the Rust global allocator compiled into @libechidna_evm2@.
evm2Allocator :: IO String
evm2Allocator
  | available = c_allocator <&> \case
      1 -> "mimalloc"
      _ -> "system"
  | otherwise = pure "none"

-- | An error if the library that is linked has another 'wireVersion': its words could mean
-- anything. 'Echidna.mkEnv' asks before the first of them goes over, with every engine, because
-- hevm takes precompiles from the library too. Later each worker would crash of it again and again.
checkWireVersion :: IO ()
checkWireVersion = when available $ do
  got <- c_wireVersion
  when (got /= wireVersion) $ fail $ "evm2 wire protocol mismatch: Haskell expects version " <> show wireVersion
    <> ", libechidna_evm2 reports version " <> show got <> " (rebuild libechidna_evm2.a)"

-- | The same object in memory. Both are evaluated first: a computation that
-- has not run yet is never the same as its result, and that would make every
-- state look new.
same :: a -> a -> Bool
same !a !b = ptrEq a b

-- * State as words, see "Echidna.Evm2.Words"

-- | An account, whole or as its difference to the one the engine has, or why the
-- engine cannot have it.
-- flags: 1 exists, 2 code follows, 4 live contract, 8 slots replace all others
account :: Maybe Contract -> Contract -> Either String Words
account old new = do
  newCode <- case old of
    Nothing -> Just <$> codeOf new
    Just o | same o.code new.code -> Right Nothing
           | otherwise -> (\before now -> if before == now then Nothing else Just now) <$> codeOf o <*> codeOf new
  (whole, slots) <- case old of
    Nothing -> (True,) <$> stored new
    Just o | same o.storage new.storage -> Right (False, Map.empty)
           | otherwise -> changedSlots <$> stored o <*> stored new
  pure $ ((1 + (if isJust newCode then 2 else 0) + (if new.external then 4 else if whole then 8 else 0)) :)
    . num (forceWord new.balance) . (maybe 0 fromIntegral new.nonce :)
    . maybe id bytes newCode
    . (fromIntegral (Map.size slots) :)
    . \end -> Map.foldrWithKey (\k v -> num k . num v) end slots
  where
    changedSlots before now
      | Map.isSubmapOfBy (\_ _ -> True) before now =
          (False, Map.differenceWith (\n b -> if n == b then Nothing else Just n) now before)
      | otherwise = (True, now)

-- | How many accounts, then the address of each and what 'account' says of it.
accounts :: Map (Expr EAddr) Words -> Words
accounts encoded = (fromIntegral (Map.size encoded) :)
  . \end -> Map.foldrWithKey (\a c -> address (forceAddr a) . c) end encoded

stored :: Contract -> Either String (Map W256 W256)
stored c = case c.storage of
  ConcreteStore m -> Right m
  _ -> Left "storage is not concrete"

codeOf :: Contract -> Either String ByteString
codeOf c = case c.code of
  RuntimeCode (ConcreteRuntimeCode bs) -> Right bs
  InitCode bs _ -> Right bs
  _ -> Left "code is not concrete"

-- * State

-- | A machine for each fuzz worker and one for replays; deployment stays in hevm.
newEvm2 :: Int -> IO Evm2
newEvm2 nworkers = do
  checkWireVersion
  Evm2 <$> newMVar Nothing <*> V.replicateM nworkers (newIORef Nothing)
    <*> (newMVar =<< newIORef Nothing) <*> pure NewCoverage <*> newIORef Map.empty <*> newIORef mempty <*> newIORef mempty

-- | The machine of the fuzz worker with this coverage slot, if it has one.
workerOf :: Evm2 -> Int -> Maybe (IORef (Maybe Worker))
workerOf evm2 slot = evm2.workers V.!? slot

-- | Forget the machine of this fuzz worker, which crashed: its next call makes a
-- new one. Only for the worker's own thread, when nothing of it uses the machine any more.
resetWorkerMachine :: Env -> Int -> IO ()
resetWorkerMachine env slot = forM_ env.evm2 $ \evm2 -> forM_ (workerOf evm2 slot) dropMachine

-- | Give the machine back to the library, if there is one. Nobody finds it here any more
-- before it is gone, so nobody uses or frees it a second time.
dropMachine :: IORef (Maybe Worker) -> IO ()
dropMachine ref = mask_ $ atomicModifyIORef' ref (Nothing,) >>= mapM_ (\worker -> c_machineFree worker.machine)

-- | The values that the last call of this fuzz worker wrote to the storage and that are not zero.
writtenBy :: Evm2 -> Int -> IO [W256]
writtenBy evm2 slot = (\writes -> [ new | (_, _, _, new) <- writes, new /= 0 ]) <$> slotWritesWithPrevBy evm2 slot

-- | Accounts whose storage the last non-reverting call of this worker modified.
touchedBy :: Evm2 -> Int -> IO [Addr]
touchedBy evm2 slot = maybe (pure Nothing) readIORef (workerOf evm2 slot) >>= maybe (pure []) (readIORef . (.touched))

-- | (contract, slot, newValue) writes of the last non-reverting call of this worker.
slotWritesBy :: Evm2 -> Int -> IO [(Addr, W256, W256)]
slotWritesBy evm2 slot = (\writes -> [ (addr, key, new) | (addr, key, _, new) <- writes ]) <$> slotWritesWithPrevBy evm2 slot

-- | (contract, slot, oldValue, newValue), the same with what the slot held before the call.
slotWritesWithPrevBy :: Evm2 -> Int -> IO [(Addr, W256, W256, W256)]
slotWritesWithPrevBy evm2 slot = maybe (pure Nothing) readIORef (workerOf evm2 slot) >>= maybe (pure []) (readIORef . (.slotWrites))

-- | The first call decides which state is the starting state.
sharedFor :: Env -> Evm2 -> VM Concrete -> IO Shared
sharedFor env evm2 vm = readMVar evm2.shared >>= \case
  -- every call comes here, and reading does not make the workers wait for each other
  Just shared -> pure shared
  Nothing -> modifyMVar evm2.shared $ \case
    Just shared -> pure (Just shared, shared)
    Nothing -> do
      let !contracts = vm.env.contracts
          live = if null (rpcUrls env) then 0 else 1
      encoded <- either (fail . ("evm2: in the starting state " <>)) pure $ traverse (account Nothing) contracts
      base <- withWords ((wireVersion :) . (fromIntegral vm.env.chainId :) . (live :) . accounts encoded) c_baseNew
      when (base == nullPtr) $ fail "evm2: evm2_base_new could not use the starting state"
      learned <- newIORef Map.empty
      learnedSlots <- newIORef Map.empty
      coverageOf <- coverageByKind env
      let shared = Shared { base, start = contracts, learned, learnedSlots, coverageOf }
      pure (Just shared, shared)

-- | For each kind of worker what is covered now, by setUp, when there are
-- several kinds and it needs a coverage of its own, see 'judgeIn'.
coverageByKind :: Env -> IO (Map CoreKind KindCoverage)
coverageByKind env = Map.fromList <$> forM kinds (\kind -> do
  entries <- concatMap Map.elems <$> traverse readIORef [env.coverageRefInit, env.coverageRefRuntime]
  copies <- forM entries $ \entry -> ((entry.kind, entry.key),) <$> copyCovEntry entry
  covered <- newIORef $ Map.fromList copies
  edgeCount <- newPrimVar 0
  pure (kind, KindCoverage { covered, edgeCount }))
  where
    conf = env.cfg.campaignConf
    kinds = filter (hasOwnCoverage conf) (kindsIn conf.cores)

hasOwnCoverage :: CampaignConf -> CoreKind -> Bool
hasOwnCoverage conf kind = case (rulesFor conf kind).newRule of
  EchidnaNew -> length kinds > 1
  -- only for the calls that hevm runs, the machine says the others
  MedusaNew -> length kinds > 1
  NewToAll -> any ((== MedusaNew) . (.newRule) . rulesFor conf) kinds
  where kinds = kindsIn conf.cores

-- | The machine of the fuzz worker with this slot, before its first call. The
-- 'VM' is that after setUp.
startWorker :: Env -> CovSlot -> VM Concrete -> IO (Shared, Worker)
startWorker env slot vm = case env.evm2 of
  Just evm2 | Just ref <- workerOf evm2 slot.slotIx -> do
    shared <- sharedFor env evm2 vm
    (shared,) <$> workerFor shared ref (countsIn env slot) (judgeIn env evm2 slot)
  _ -> fail "evm2: no machine for this worker"

-- | The machine, made at the first call. With a slot it also counts how often
-- each instruction runs, and with a kind it says what is new to that.
workerFor :: Shared -> IORef (Maybe Worker) -> Maybe CovSlot -> Maybe (CoreKind, NewRule) -> IO Worker
workerFor shared ref counts rule = readIORef ref >>= \case
  Just worker -> pure worker
  Nothing -> do
    machine <- c_machineNew shared.base
    when (machine == nullPtr) $ fail "evm2: evm2_machine_new panicked"
    holds <- newIORef $! shared.start
    units <- newIORef IntMap.empty
    codes <- newIORef IntMap.empty
    alone <- newIORef False
    asked <- newIORef Nothing
    advice <- newIORef noAdvice
    touched <- newIORef []
    slotWrites <- newIORef []
    reqBuf <- newWordBuf
    -- nobody else knows the machine yet
    flip onException (c_machineFree machine) $ do
      forM_ counts $ const $ c_machineCount machine >>= checkStatus "evm2_machine_count"
      forM_ rule $ \(kind, new) -> when (new == MedusaNew) $
        c_machineJudge machine (fromIntegral (fromEnum kind)) >>= checkStatus "evm2_machine_judge"
    let judge = case rule of
          Just (kind, MedusaNew) -> Just $ BySteps $ coveragesOf shared kind
          Just (kind, _) -> ByCoverage <$> nonEmpty (coveragesOf shared kind)
          Nothing -> Nothing
        worker = Worker { machine, holds, units, codes, alone, counts, judge, asked, advice, touched, slotWrites, reqBuf }
    writeIORef ref (Just worker)
    pure worker

-- | The coverages beside that of all workers to which calls of this kind are added.
-- By the first one Echidna's rule says what is new.
coveragesOf :: Shared -> CoreKind -> [KindCoverage]
coveragesOf shared kind = mapMaybe (`Map.lookup` shared.coverageOf) $
  kind : [ Foundry | not (isMedusish kind), kind /= Foundry ]

-- | Note which contracts the machine has now. They are compared by pointer,
-- so it has to be the map itself, not a computation that gives it.
hold :: Worker -> Contracts -> IO ()
hold worker !contracts = writeIORef worker.holds contracts

-- | The machine now has a state that nobody here knows.
forgetState :: Worker -> IO ()
forgetState worker = hold worker Map.empty

-- | The machine broke, and the library has put a new one in its place. That is in the
-- starting state and numbers the codes anew.
machineBroke :: Evm2 -> Shared -> Worker -> IO ()
machineBroke evm2 shared worker = do
  hold worker shared.start
  forgetCodes worker
  note evm2 "evm2: a machine panicked and was replaced" []

-- | The machine is about to number the codes from the start again.
forgetCodes :: Worker -> IO ()
forgetCodes worker = writeIORef worker.units IntMap.empty >> writeIORef worker.codes IntMap.empty

-- | Bring the machine to these contracts. Usually it has them already, from
-- the call before, or they are those of the starting state. If it cannot have
-- them, this says why, and it keeps the state that it has, or after a panic that of the start.
sync :: Evm2 -> Shared -> Worker -> Contracts -> IO (Either String ())
sync evm2 shared worker !contracts = do
  held <- readIORef worker.holds
  if | same held contracts -> pure $ Right ()
     | same contracts shared.start -> reset (\act -> act nullPtr 0)
     | otherwise -> do
         learned <- readIORef shared.learned
         let changes = Merge.mergeA
               (Merge.mapMissing $ \_ _ -> (0 :))
               (Merge.traverseMissing $ \a c -> account (Map.lookup (forceAddr a) learned) c)
               (Merge.zipWithMaybeAMatched $ \_ old new -> if unchanged old new then Right Nothing else Just <$> account (Just old) new)
               shared.start contracts
         either (pure . Left) (\encoded -> do
           note evm2 "evm2: state sent to the machine" []
           reset $ withWordsIn worker.reqBuf (accounts encoded)) changes
  where
    reset withInput = do
      hold worker Map.empty -- in case this is interrupted
      withInput (c_machineReset worker.machine) >>= \case
        status | status == ansReplaced -> Left "evm2 reset panicked" <$ machineBroke evm2 shared worker
        status -> do
          checkStatus "evm2_machine_reset" status
          Right () <$ hold worker contracts
    unchanged a b = same a b
      || same a.storage b.storage && a.balance == b.balance && a.nonce == b.nonce && a.code == b.code

-- * Calls

-- | Run a call only for its result and the state after it, or 'Nothing' when
-- hevm has to do it. The first 'VM' is that at the end of the call, before a revert
-- is undone.
--
-- Nobody starts this machine again as a worker's is. So when it is dead it goes, hevm
-- runs the call, and the next one makes a new machine.
replayEvm2 :: Env -> Evm2 -> VM Concrete -> Tx -> IO (Maybe (VM Concrete, (VMResult Concrete, VM Concrete)))
replayEvm2 env evm2 vm tx = withMVar evm2.replayer $ \worker ->
  try (callEvm2 env evm2 { reports = NoCoverage } (Just worker) Nothing Nothing (const (pure Nothing)) tx vm) >>= \case
    Right (Right (end, result, after, _)) -> pure $ Just (end, (result, after))
    Right (Left _) -> pure Nothing
    Left Evm2DeadMachine -> do
      dropMachine worker
      Nothing <$ noteCause evm2 "a machine for replays was dead, the next replay gets a new one"
    Left e -> throwIO e

-- | Ask a contract something in the machine of a fuzz worker, which has the
-- state already. The call leaves no trace there and none in the 'VM' after it.
-- 'Nothing' when hevm has to do it.
askEvm2 :: Env -> Evm2 -> CovSlot -> VM Concrete -> Tx -> IO (Maybe (VMResult Concrete, VM Concrete))
askEvm2 env evm2 slot vm tx =
  callEvm2 env evm2 { reports = OnlyAnswer } (workerOf evm2 slot.slotIx) (countsIn env slot) (judgeIn env evm2 slot) (const (pure Nothing)) tx vm >>= \case
    Right (_, result, after, _) -> pure $ Just (result, after)
    Left why -> Nothing <$ noteRefused evm2 why

-- | Ask a contract many things at once, each about the state in the 'VM': what
-- the function with this calldata returns. 'Nothing' when it does not simply
-- return: it reverted, emitted an event, or needs what evm2 does not have. Then
-- 'askEvm2' says more. It is one step into Rust that builds no 'VM', for the
-- questions after every call, which nearly always just return.
askAll :: Env -> Evm2 -> CovSlot -> VM Concrete -> Addr -> Addr -> Word64 -> [ByteString] -> IO [Maybe ByteString]
askAll env evm2 slot vm sender target gas questions = case workerOf evm2 slot.slotIx of
  Just ref | not env.cfg.allEvents, not (hasSelfdestructed vm target), Map.member (LitAddr target) vm.env.contracts -> do
    shared <- sharedFor env evm2 vm
    worker <- workerFor shared ref (countsIn env slot) (judgeIn env evm2 slot)
    sync evm2 shared worker vm.env.contracts >>= \case
      Left _ -> pure none
      Right () -> withWordsIn worker.reqBuf input $ \p n -> alloca $ \len -> do
        out <- c_machineCheck worker.machine p n len
        size <- peek len
        checkFirst out size
        answers <- flip evalStateT out $ word64 >>= \case
          code | code == ansDone -> times getOne
          code | code == ansReplaced -> none <$ lift (machineBroke evm2 shared worker)
          code -> lift $ unknownAnswer code
        answers <$ c_free out size
  _ -> pure none
  where
  input = blockWords vm.block . address sender . address target . (gas :) . num 0
    . (fromIntegral (length questions) :) . \end -> foldr bytes end questions
  none = Nothing <$ questions
  -- what came of one question has numbers of its own, see @evm2/src/check.rs@. Only behind the
  -- last one stands an answer as to a call
  getOne = word64 >>= \case
    0 -> do
      output <- getBytes
      quiet <- null <$> getLogs
      pure $ if quiet then Just output else Nothing
    1 -> Nothing <$ getBytes <* getLogs
    2 -> Nothing <$ getBytes
    _ -> Nothing <$ (word64 >>= \case
      code | code == ansMissingAccount -> void getAddress
      code | code == ansMissingSlot -> getAddress >> void getNum
      _ -> void getBytes)

-- | Where the machine of a fuzz worker counts. When the engines are compared,
-- hevm runs every call and counts it.
countsIn :: Env -> CovSlot -> Maybe CovSlot
countsIn env slot = if env.hitCountBudget > 0 && env.cfg.campaignConf.engine == FastEvm then Just slot else Nothing

-- | The kind of the fuzz worker with this slot and its rule, when a call is new
-- if it is new to the workers of that kind. By Medusa's rule it always is so,
-- by Echidna's only when there are other kinds: a worker would else keep nothing
-- that another kind found first. Without this a call is new if it is new to all.
-- Foundry workers go by that, for their corpus is in the core and what is new
-- here only becomes a file. But a medusish worker shall change nothing for the
-- others: beside one, theirs is what foundry and echidna workers covered.
judgeIn :: Env -> Evm2 -> CovSlot -> Maybe (CoreKind, NewRule)
judgeIn env evm2 slot
  | evm2.reports == AllCoverage || slot.slotIx >= getNFuzzWorkers conf = Nothing
  | rule == MedusaNew || hasOwnCoverage conf kind = Just (kind, rule)
  | otherwise = Nothing
  where
    conf = env.cfg.campaignConf
    kind = coreOf conf.cores slot.slotIx
    rule = (rulesFor conf kind).newRule

-- | A machine that says which calls are new by Medusa's rule, and compares them
-- only with those that it was asked about before.
newtype Judging = Judging (IORef (Maybe Worker))

newJudging :: IO Judging
newJudging = Judging <$> newIORef Nothing

-- | From now on compare with nothing that it was asked about until now. The
-- 'VM' is that after setUp.
judgeAfresh :: Env -> Evm2 -> VM Concrete -> Judging -> IO ()
judgeAfresh env evm2 vm (Judging ref) = do
  shared <- sharedFor env evm2 vm
  worker <- workerFor shared ref Nothing Nothing
  c_machineJudgeAlone worker.machine >>= checkStatus "evm2_machine_judge_alone"
  writeIORef ref $ Just worker { judge = Just (BySteps []) }

-- | Whether this call is new to the machine, or 'Nothing' when evm2 cannot run it.
isNewTo :: Env -> Evm2 -> Judging -> VM Concrete -> Tx -> IO (Maybe Bool)
isNewTo env evm2 (Judging ref) vm tx =
  callEvm2 env evm2 { reports = NoCoverage } (Just ref) Nothing Nothing (const (pure Nothing)) tx vm <&> \case
    Right (_, _, _, new) -> Just new
    Left _ -> Nothing

-- | The coverages of 'coveragesOf' for a call of this worker that hevm runs, when
-- 'judgeIn' says that calls are judged by one. The 'VM' is that before the call.
judgedBy :: Env -> Evm2 -> CovSlot -> VM Concrete -> IO [KindCoverage]
judgedBy env evm2 slot vm = case judgeIn env evm2 slot of
  Nothing -> pure []
  Just (kind, _) -> (`coveragesOf` kind) <$> sharedFor env evm2 vm

-- | The engine for replays that need the coverage of each call. If the machine dies the
-- caller gets the error, and the next replay a new machine, see 'replayEvm2'.
withReplayer :: Evm2 -> (Evm2 -> IO a) -> IO a
withReplayer evm2 act = withMVar evm2.replayer $ \machine ->
  act evm2 { workers = V.singleton machine, reports = AllCoverage } `catch` \e -> do
    when (e == Evm2DeadMachine) $ dropMachine machine
    throwIO e

-- | Run a call, or 'Nothing' when hevm has to do it. The 'VM' is that before
-- the call. The first result is the 'VM' at the end of the call, before a
-- revert is undone; the last one says whether coverage grew, or with a kind
-- whether the call is new to that. With a slot, its hit counts grow too, some
-- calls later. A call that a core chose is told to it, once, by the run that
-- ends; if hevm has to do it, by 'tellResult'.
callEvm2
  :: Env -> Evm2 -> Maybe (IORef (Maybe Worker)) -> Maybe CovSlot -> Maybe (CoreKind, NewRule) -> (Contract -> IO (Maybe CovEntry)) -> Tx -> VM Concrete
  -> IO (Either String (VM Concrete, VMResult Concrete, VM Concrete, Bool))
callEvm2 env evm2 machineOf counts judge entryOf tx vm0 = do
  started <- maybe (pure Nothing) readIORef machineOf
  -- first of all: a call that ends before the machine runs it wrote nothing that is known here
  forM_ started $ \worker -> do
    writeIORef worker.touched []
    writeIORef worker.slotWrites []
  -- of a call that a core chose; the call itself is not decoded yet
  calldata <- maybe (pure Nothing) (fmap (fmap snd) . readIORef . (.asked)) started
  callWith calldata
  where
  callWith calldata
   | Just ref <- machineOf, supported = do
      shared <- sharedFor env evm2 vm0
      worker <- workerFor shared ref counts judge
      let vm = vm0 & #traces .~ emptyEvents
      sync evm2 shared worker vm.env.contracts >>= either (pure . Left) (const $ callIn shared worker calldata vm)
   | otherwise = pure (Left "kind of call")
   where
    supported = not env.cfg.allEvents && not (hasSelfdestructed vm0 tx.dst)
      && Map.member (LitAddr tx.dst) vm0.env.contracts
      && (isJust calldata || case tx.call of { SolCall _ -> True; SolCalldata _ -> True; _ -> False })
  -- the machine has the state of this 'VM'
  callIn shared worker calldata vm = do
      ready <- execStateT (setupTxAs calldata tx) vm
      let alone = evm2.reports == AllCoverage
      forget <- (|| alone) <$> readIORef worker.alone
      writeIORef worker.alone alone
      -- until the answer is in, nothing is known about the machine's state
      hold worker Map.empty
      let run = untilKnown $ withWordsIn worker.reqBuf (input ready forget) $ \p n -> alloca $ \len -> do
            when forget $ writeIORef worker.units IntMap.empty
            asked <- readIORef worker.asked
            out <- maybe c_machineCall (c_coreCall . fst) asked worker.machine p n len
            size <- peek len
            checkFirst out size
            answer <- flip evalStateT out $ do
              answer <- getAnswer env evm2 shared worker entryOf vm ready
              when (isRight answer && isJust asked) $ getAdvice worker
              pure answer
            c_free out size
            when (isRight answer) $ forM_ asked $ const $ writeIORef worker.asked Nothing
            pure answer
      run >>= \case
        Left (Missing _ _) -> pure (Left "evm2: repeated missing state") -- the next call sends the state again
        Left (Refused why) -> pure (Left why) -- its state is that before the call
        Left CoreFailed -> do
          writeIORef worker.asked Nothing
          callEvm2 env evm2 machineOf counts judge entryOf tx vm0
        Right done -> pure (Right done)
  input ready forget = blockWords ready.block . address tx.src . address tx.dst . num tx.value . (ready.state.gas :) . num tx.gasprice
    . bytes (forceBuf ready.state.calldata) . ((if evm2.reports == OnlyAnswer then 2 else if forget then 1 else 0) :)

blockWords :: Block -> Words
blockWords block = num (forceWord block.number) . num (forceWord block.timestamp)
  . address (forceAddr block.coinbase) . num block.baseFee . num block.prevRandao . num (fromIntegral block.gaslimit)

getLogs :: Reader [Expr Log]
getLogs = times $ do
  a <- getAddress
  topics <- times getNum
  LogEntry (WAddr (LitAddr a)) <$> (ConcreteBuf <$> getBytes) <*> pure (Lit <$> topics)

-- | The state after a reverted call: that before it, but later. What the call was
-- and how it ended stays, the tests look at it. 'ready' is the 'VM' that was set
-- up for the call. Nothing in the new state refers to that one.
revertedTo :: VM Concrete -> VM Concrete -> VMResult Concrete -> VM Concrete
revertedTo vm ready result = vm
  & #block !~ ready.block
  & #result !~ Just result
  & #state % #calldata !~ ready.state.calldata
  & #state % #callvalue !~ ready.state.callvalue
  & #state % #codeContract !~ ready.state.codeContract

data NoAnswer
  = Missing MissingKey (IO ()) -- ^ This is missing. Do that and run the call again
  | Refused String
  | CoreFailed -- ^ Run the call without it. The core says why when it is asked for the next call

-- | Something of the live chain that no machine has yet.
data MissingKey = MissingAccount Addr | MissingSlot Addr W256
  deriving (Eq, Show)

-- | Run a call again as long as something is missing for it that can be had. If the same is
-- missing twice in a row, to get it did not help and would not the next time. Then it stays
-- 'Missing', and hevm has to run the call.
untilKnown :: IO (Either NoAnswer a) -> IO (Either NoAnswer a)
untilKnown act = go Nothing
  where
  go before = act >>= \case
    Left (Missing key learn) | Just key /= before -> learn >> go (Just key)
    result -> pure result

getAnswer
  :: Env -> Evm2 -> Shared -> Worker -> (Contract -> IO (Maybe CovEntry)) -> VM Concrete -> VM Concrete
  -> Reader (Either NoAnswer (VM Concrete, VMResult Concrete, VM Concrete, Bool))
getAnswer env evm2 shared worker entryOf vm ready = word64 >>= \case
  code | code == ansDone -> do
    reverted <- (== 1) <$> word64
    gasLeft <- word64
    number <- getNum
    timestamp <- getNum
    output <- ConcreteBuf <$> getBytes
    logs <- getLogs
    learned <- lift $ readIORef shared.learned
    changes <- times getChange
    lift $ writeIORef worker.touched $ if reverted then [] else [ change.changedAt | change <- changes, not (null change.slots) ]
    liveSlots <- lift $ readIORef shared.learnedSlots
    let writes =
          [ (change.changedAt, slot, slotBefore known live slot, value)
          | not reverted, change <- changes
          , let isNew = testBit change.flags 1
                known = if isNew then Nothing else contractBefore learned vm.env.contracts change
                live slot = if isNew then Nothing else Map.lookup (change.changedAt, slot) liveSlots
          , (slot, value) <- change.slots ]
    -- evaluated, or the list could refer to the state before the call
    lift $ writeIORef worker.slotWrites $! foldl' (\() (!_, !_, !_, !_) -> ()) () writes `seq` writes
    let !contracts = foldl' (applyChange learned) vm.env.contracts changes
        result = if reverted then VMFailure (Revert output) else VMSuccess output
        !earlier = ready.logs
        -- All of it is evaluated. A field that nobody reads could else refer to the 'VM'
        -- before the call, and that one to the 'VM' before it.
        end = ready & #result !~ Just result
                    & #logs !~ reverse logs ++ earlier
                    & #burned !~ ready.burned + (ready.state.gas - gasLeft)
                    & #env !~ vm.env
                    & #env % #contracts !~ contracts
                    & #block % #number !~ Lit number
                    & #block % #timestamp !~ Lit timestamp
        after
          | reverted = revertedTo vm ready result
              & #logs !~ end.logs
              & #burned !~ end.burned
          | otherwise = end
    lift $ hold worker $ if reverted then vm.env.contracts else contracts
    grew <- if evm2.reports == OnlyAnswer then pure False else getCoverage env evm2 worker entryOf (fromEnum $ getResult result)
    pure $ Right (end, result, after, grew)
  code | code == ansMissingAccount || code == ansMissingSlot ->
    Left . uncurry Missing <$> getMissingKey (withWordsIn worker.reqBuf) env shared code
  code | code == ansRefused -> do
    why <- getBytes
    lift $ hold worker vm.env.contracts
    pure $ Left $ Refused $ T.unpack $ decodeUtf8Lenient why
  code | code == ansCoreFailed -> do
    lift $ hold worker shared.start
    pure $ Left CoreFailed
  code | code == ansReplaced -> do
    lift $ machineBroke evm2 shared worker
    pure $ Left $ Refused "evm2 panicked"
  code -> lift $ unknownAnswer code

-- | What the machine lacks: 'ansMissingAccount' or 'ansMissingSlot'. The action
-- gets it, for all machines.
getMissing :: Env -> Shared -> Word64 -> Reader (IO ())
getMissing env shared kind = snd <$> getMissingKey withWords env shared kind

-- | And what it is. The first argument sends the words. The action does that when it
-- runs, and then the call that lacked something is over, so it can use the same memory.
getMissingKey
  :: (Words -> (Ptr Word64 -> CSize -> IO Word64) -> IO Word64)
  -> Env -> Shared -> Word64 -> Reader (MissingKey, IO ())
getMissingKey send env shared kind = getAddress >>= \a -> case kind of
  _ | kind == ansMissingAccount -> pure $ (MissingAccount a,) $ do
    c <- fetchAccount env a
    -- the machines first: a state sent to one leaves out what they know
    encoded <- either (fail . (("evm2: of the live contract " <> show a <> " ") <>)) pure $ account Nothing c
    send (address a . encoded) (c_learnAccount shared.base) >>= checkStatus "evm2_learn_account"
    atomicModifyIORef' shared.learned $ \m -> (Map.insert a c m, ())
  _ -> getNum <&> \slot -> (MissingSlot a slot,) $ do
    value <- fetchSlot env a slot
    -- here first: as soon as the machines have it another worker can write to it
    atomicModifyIORef' shared.learnedSlots $ \m -> (Map.insert (a, slot) value m, ())
    send (address a . num slot . num value) (\p _ -> c_learnSlot shared.base p) >>= checkStatus "evm2_learn_slot"

-- | An account that a call changed: what is new of it.
data Change = Change
  { changedAt :: Addr
  , flags :: Word64
  , balance :: W256
  , nonce :: Word64
  , code :: ByteString
  , slots :: [(W256, W256)]
    -- ^ By their keys, the lowest first and each once, see @Change@ in @evm2/src/lib.rs@
  }

getChange :: Reader Change
getChange = do
  changedAt <- getAddress
  flags <- word64
  balance <- getNum
  nonce <- word64
  code <- if testBit flags 0 then getBytes else pure ""
  slots <- times $ (,) <$> getNum <*> getNum
  pure Change { changedAt, flags, balance, nonce, code, slots }

-- | The account before a change, if there was one. The first argument is what was learned
-- from the live chain.
contractBefore :: Map Addr Contract -> Contracts -> Change -> Maybe Contract
contractBefore learned contracts change = Map.lookup (LitAddr change.changedAt) contracts <|> Map.lookup change.changedAt learned

-- | What a slot of this contract held. The second argument says what the live chain has
-- there, if a call asked for it: that is not in the contract until something is written.
slotBefore :: Maybe Contract -> (W256 -> Maybe W256) -> W256 -> W256
slotBefore contract live slot = fromMaybe 0 $ Map.lookup slot written <|> live slot
  where written = maybe Map.empty (fromRight Map.empty . stored) contract

-- | The contracts after a change. The first argument is what was learned from the live chain.
applyChange :: Map Addr Contract -> Contracts -> Change -> Contracts
applyChange learned contracts change = Map.insert (LitAddr change.changedAt) new contracts
  where
  fresh = initialContract (RuntimeCode (ConcreteRuntimeCode change.code))
  known = fromMaybe emptyAccount $ contractBefore learned contracts change
  old | testBit change.flags 1 = fresh
      | testBit change.flags 0 = fresh { storage = known.storage } :: Contract
      | otherwise = known
  !storage = case old.storage of
    before | null change.slots -> before
    ConcreteStore before ->
      let !written = Map.fromList change.slots
      in ConcreteStore $! Map.union written before
    -- No machine gets such an account, see 'account'. In a concrete 'VM' nothing can
    -- go on with a symbolic storage.
    _ -> throw $ Evm2CallFailed "evm2: non-concrete storage in applyChange"
  !new = old { balance = Lit change.balance, nonce = Just (fromIntegral change.nonce), storage } :: Contract

-- | hevm had to run a call. If the core of a foundry worker chose it, tell it how
-- the call ended. Of the rest that hevm saw it learns nothing.
tellResult :: Evm2 -> CovSlot -> VMResult Concrete -> IO ()
tellResult evm2 slot result = forM_ (workerOf evm2 slot.slotIx) $ \ref -> readIORef ref >>= \started ->
  forM_ started $ \worker -> readIORef worker.asked >>= \asked -> forM_ asked $ \(core, _) -> do
    writeIORef worker.asked Nothing
    withWordsIn worker.reqBuf how $ \p n -> alloca $ \len -> do
      out <- c_coreTellPlain core p n len
      size <- peek len
      checkFirst out size
      flip evalStateT out $ word64 >>= \went -> when (went == ansDone) $ getAdvice worker
      c_free out size
  where
    how = case result of
      VMSuccess output -> (0 :) . bytes (forceBuf output)
      VMFailure (Revert output) -> (1 :) . bytes (forceBuf output)
      VMFailure AssumeCheatFailed -> (2 :) . bytes ""
      _ -> (1 :) . bytes ""

-- | What a core says after it was told of a call.
getAdvice :: Worker -> Reader ()
getAdvice worker = do
  _newToFoundry <- word64
  keepAs <- listToMaybe <$> times int
  forget <- times int
  lift $ writeIORef worker.advice Advice { keepAs, forget }

-- | What the call reached for the first time. Same marks as 'addCoverage':
-- a call depth per instruction, jumps, and the result at the last instruction.
-- Whether there was any new to all workers, or to those of its kind, see 'judgeIn'.
getCoverage :: Env -> Evm2 -> Worker -> (Contract -> IO (Maybe CovEntry)) -> Int -> Reader Bool
getCoverage env evm2 worker entryOf result = do
  void $ times $ do
    unit <- int
    creation <- (== 1) <$> word64
    code <- getBytes
    lift $ do
      let contract = initialContract $ if creation then InitCode code mempty else RuntimeCode (ConcreteRuntimeCode code)
      if evm2.reports == NewCoverage
        then do
          entry <- entriesOf contract
          when (any (\kind -> isMedusish kind || kind == Foundry) env.cfg.campaignConf.cores) $ sameAsBefore unit entry
          modifyIORef' worker.units $ IntMap.insert unit entry
        else modifyIORef' worker.codes $ IntMap.insert unit contract
  let entryAt unit = IntMap.lookup unit <$> readIORef worker.units >>= \case
        Just entry -> pure entry
        Nothing -> IntMap.lookup unit <$> readIORef worker.codes >>= \case
          Just known -> do
            entry <- entriesOf known
            entry <$ modifyIORef' worker.units (IntMap.insert unit entry)
          -- the machine has to tell each code before its number, so this is a mistake
          -- in it. What the call reached there is not marked
          Nothing -> Nothing <$ noteCause evm2 "coverage of an unknown code left out"
  blocks <- times $ do
    entry <- lift . entryAt =<< int
    depth <- int
    or <$> times (int >>= \pc -> lift $ inEach entry $ mark depth pc)
  edges <- times $ do
    entry <- lift . entryAt =<< int
    source <- int
    target <- int
    lift $ inEach entry $ \kindOnly e -> case e.edges of
      Just bitmap -> recordEdge (maybe env.coverageEdgePoints (.edgeCount) kindOnly) bitmap source target
      Nothing -> pure False
  lastEntry <- lift . entryAt =<< int
  lastPc <- int
  grew <- lift $ inEach lastEntry $ \_ entry -> if lastPc >= entry.len then pure False else do
    old <- fetchOrPrimArray entry.bits (2 * lastPc + 1) (bit result)
    pure $ not (old `testBit` result)
  newToKind <- (== 1) <$> word64
  lift . settle evm2 worker =<< word64
  pure $ case worker.judge of
    Just (BySteps _) -> newToKind
    _ -> or blocks || or edges || grew
  where
    ofKinds = case worker.judge of { Just (ByCoverage kinds) -> toList kinds; Just (BySteps kinds) -> kinds; Nothing -> [] }
    entriesOf contract = entryOf contract >>= traverse (\entry ->
      (entry,) <$> traverse (\coverage -> (coverage,) <$> entryLike coverage entry) ofKinds)
    -- A contract that was deployed before with other immutables is another code for
    -- the machine, but has one entry here. Without this every new one would look new
    -- there: a whole run of a foundry worker would come back for it, and the machine of a
    -- medusish worker would keep them all.
    sameAsBefore unit entry = do
      known <- readIORef worker.units
      let earlier = [ before | Just (new, _) <- [entry], (before, Just (old, _)) <- IntMap.toList known, ptrEq new old, before /= unit ]
      forM_ (listToMaybe earlier) $ \before ->
        c_sameCode worker.machine (fromIntegral unit) (fromIntegral before)
    -- Mark something in the coverage of all workers and, if the kind of this
    -- one has others, there too. The first of those then says whether it was new.
    inEach Nothing _ = pure False
    inEach (Just (entry, others)) act = do
      new <- act Nothing entry
      newToOthers <- forM others $ \(coverage, own) -> act (Just coverage) own
      pure $ fromMaybe new $ listToMaybe newToOthers
    mark depth pc kindOnly entry
      | pc >= entry.len = pure False
      | otherwise = do
          old <- fetchOrPrimArray entry.bits (2 * pc) (bit depth)
          _ <- fetchOrPrimArray entry.bits (2 * pc + 1) (bit (fromEnum Stop))
          when (old == 0 && isNothing kindOnly) $ void $ fetchAddInt env.coveragePoints 1
          pure $ not (old `testBit` depth)

-- | The entry of a code in the coverage of a kind, made when it is not there.
entryLike :: KindCoverage -> CovEntry -> IO CovEntry
entryLike coverage entry = Map.lookup place <$> readIORef coverage.covered >>= \case
  Just known -> pure known
  Nothing -> do
    new <- newCovEntryLike entry
    atomicModifyIORef' coverage.covered $ \entries -> case Map.lookup place entries of
      Just known -> (entries, known) -- another worker was faster
      Nothing -> (Map.insert place new entries, new)
  where place = (entry.kind, entry.key)

-- | Do what the machine asks for after a call: 2 take its counts, 1 the numbers
-- of the codes start again.
settle :: Evm2 -> Worker -> Word64 -> IO ()
settle evm2 worker todo = do
  when (testBit todo 1) $ takeCounts evm2 worker
  when (startAgain todo) $ forgetCodes worker

startAgain :: Word64 -> Bool
startAgain todo = testBit todo 0

-- | Add what the machine has counted to the hit counts of its worker. Only the
-- worker's own thread may do this. A frame that stopped half way in a block
-- comes as a piece of its own: the block up to the instruction that failed.
takeCounts :: Evm2 -> Worker -> IO ()
takeCounts evm2 worker = void $ takeCountsAnd evm2 worker $ pure ()

-- | And read the same words in another way.
takeCountsAnd :: Evm2 -> Worker -> Reader a -> IO (Maybe a)
takeCountsAnd evm2 worker other = forM worker.counts $ \slot -> do
  units <- readIORef worker.units
  -- not to be interrupted: the machine gives each count only once
  mask_ $ alloca $ \len -> do
    out <- c_machineCounts worker.machine len
    size <- peek len
    seen <- evalStateT other out
    flip evalStateT out $ do
      twice <- int
      when (twice > 0) $ lift $ atomicModifyIORef' evm2.notes $ \m ->
        (Map.insertWith (+) "evm2: calls run twice, to see where an inner call stopped" twice m, ())
      nUnits <- int
      replicateM_ nUnits $ do
        unit <- int
        target <- case IntMap.lookup unit units of
          Just (Just (entry, _)) | entry.countsEligible -> lift $ Just . fst <$> slotEntryFor slot entry
          _ -> pure Nothing
        nPieces <- int
        replicateM_ nPieces $ do
          entries <- int
          reverted <- int
          nPcs <- int
          replicateM_ nPcs $ do
            pc <- int
            lift $ forM_ target $ \se -> when (pc < se.len) $ do
              add se.execCount pc entries
              add se.failedCount pc reverted
    seen <$ c_free out size
  where
    add counters pc n = readPrimArray counters pc >>= writePrimArray counters pc . (+ n)

-- | The last counts of the worker with this coverage slot, when it ends. Only
-- its own thread may do this.
handInCounts :: Env -> Int -> IO ()
handInCounts env slot = forM_ env.evm2 $ \evm2 ->
  forM_ (workerOf evm2 slot) $ \ref -> readIORef ref >>= mapM_ (takeCounts evm2)

-- * Values of a live chain, with the same answers as for hevm

fetchAccount :: Env -> Addr -> IO Contract
fetchAccount env a = case rpcUrls env of
  [] -> pure emptyAccount
  urls -> safeFetchContractFrom env.rpcWaits env.forkContracts env.fetchSession (rpcBlockOf env) urls a >>= \case
    EVM.Fetch.FetchSuccess c _ -> pure c
    EVM.Fetch.FetchFailure _ -> pure emptyAccount
    EVM.Fetch.FetchError e -> error $ "ERROR: Failed to fetch contract " <> show a <> " " <> T.unpack e

fetchSlot :: Env -> Addr -> W256 -> IO W256
fetchSlot env a slot = case rpcUrls env of
  [] -> pure 0
  urls -> safeFetchSlotFrom env.rpcWaits env.fetchSession (rpcBlockOf env) urls a slot >>= \case
    EVM.Fetch.FetchSuccess value _ -> pure value
    EVM.Fetch.FetchFailure _ -> pure 0
    EVM.Fetch.FetchError e -> error $ "ERROR: Failed to fetch slot " <> show slot <> " of " <> show a <> " " <> T.unpack e

rpcUrls :: Env -> [T.Text]
rpcUrls env = maybe [] (: env.cfg.fallbackRpcUrls) env.cfg.rpcUrl

rpcBlockOf :: Env -> EVM.Fetch.BlockNumber
rpcBlockOf env = maybe EVM.Fetch.Latest (EVM.Fetch.BlockNumber . fromIntegral) env.cfg.rpcBlock

-- * Comparing with hevm

-- | Count why calls went to hevm; the first time and at each power of ten it is printed.
noteRefused :: Evm2 -> String -> IO ()
noteRefused evm2 why = note evm2 ("evm2: call given to hevm: " <> why) []

noteCompared :: Evm2 -> Tx -> Bool -> [String] -> IO ()
noteCompared evm2 tx missed differences = do
  note evm2 "evm2: calls compared" []
  when missed $ note evm2 ("evm2: coverage only seen by hevm: " <> name) []
  unless (null differences) $ note evm2 ("evm2: DIFFERENT: " <> name) $ take 6 $ map (take 300) differences
  where name = callName tx

callName :: Tx -> String
callName tx = case tx.call of { SolCall (f, _) -> T.unpack f; _ -> "call" }

-- | The gas of a call in both engines. A difference is counted apart from the
-- others: only a contract that reads its gas can see it.
noteGas :: Evm2 -> Tx -> Word64 -> Word64 -> IO ()
noteGas evm2 tx ours theirs = when (ours /= theirs) $
  note evm2 ("evm2: gas differs from hevm: " <> callName tx) [show ours <> " / " <> show theirs]

-- | Something on which the engines do not agree.
noteCause :: Evm2 -> String -> IO ()
noteCause evm2 cause = note evm2 ("evm2: " <> cause) []

note :: Evm2 -> String -> [String] -> IO ()
note evm2 what details = do
  n <- countNote evm2 what
  when (n `elem` takeWhile (<= n) (iterate (* 10) (1 :: Int))) $
    hPutStrLn stderr $ unlines $ (what <> " (" <> show n <> ")") : map ("  " <>) details

-- | Only count it, for the totals at the end.
countNote :: Evm2 -> String -> IO Int
countNote evm2 what = noteMany evm2 what 1

noteMany :: Evm2 -> String -> Int -> IO Int
noteMany evm2 what more = atomicModifyIORef' evm2.notes $ \m ->
  let !n = maybe more (+ more) (Map.lookup what m) in (Map.insert what n m, n)

-- | Two ways to run the same in evm2 do not agree.
noteDifferent :: Evm2 -> String -> [String] -> IO ()
noteDifferent evm2 what differences = note evm2 ("evm2: DIFFERENT: " <> what) $ take 6 $ map (take 300) differences

-- | A sequence of evm2 was run in hevm as well. With the first call that
-- ended differently, its place in the sequence and what differs; this is
-- printed every time.
noteChecked :: Evm2 -> Maybe (Int, Tx, [String]) -> IO ()
noteChecked evm2 = \case
  Nothing -> note evm2 "evm2: sequences checked in hevm, same" []
  Just (n, tx, differences) -> do
    let what = "evm2: sequences checked in hevm, DIFFERENT"
    total <- countNote evm2 what
    hPutStrLn stderr $ unlines $ (what <> " (" <> show total <> "): call " <> show n <> ", " <> callName tx)
      : map ("  " <>) (take 6 $ map (take 300) differences)

-- | All counts, for the end of a campaign.
noteTotals :: Evm2 -> IO ()
noteTotals evm2 = do
  notes <- readIORef evm2.notes
  unless (Map.null notes) $ hPutStrLn stderr $ unlines $
    "evm2: totals" : [ "  " <> show n <> " x " <> what | (what, n) <- Map.toList notes ]

-- | What differs, evm2 first and hevm second. Gas has its own count, see
-- noteGas. With a gas price it also shows in the balance of the senders, so
-- that is left out then.
sameOutcome :: (VMResult Concrete, VM Concrete) -> (VMResult Concrete, VM Concrete) -> [String]
sameOutcome (r1, vm1) (r2, vm2) = concat
  [ [ "result: " <> brief r1 <> " / " <> brief r2 | brief r1 /= brief r2 ]
  , [ "events: " <> show (length vm1.logs) <> " / " <> show (length vm2.logs) | vm1.logs /= vm2.logs ]
  , [ "time" | (vm1.block.timestamp, vm1.block.number) /= (vm2.block.timestamp, vm2.block.number) ]
  , concat $ Map.elems $ Merge.merge (only "evm2") (only "hevm") both vm1.env.contracts vm2.env.contracts
  ]
  where
    brief = \case
      VMSuccess out -> "ok " <> show out
      VMFailure (Revert out) -> "revert " <> show out
      VMFailure e -> "error " <> show e
      _ -> "query"
    only who = Merge.mapMaybeMissing $ \a c -> if c.external || trivial c then Nothing else Just
      [ "only " <> who <> " has " <> show a <> ": balance " <> show (forceWord c.balance) <> ", "
        <> show (BS.length $ fromRight "" $ codeOf c) <> " bytes of code, " <> show (Map.size $ nonZero $ slotsOf c) <> " slots" ]
    trivial c = forceWord c.balance == 0 && codeOf c == Right "" && (nonZero <$> stored c) == Right Map.empty
    slotsOf = fromRight Map.empty . stored
    nonZero = Map.filter (/= 0)
    both = Merge.zipWithMaybeMatched $ \a c d ->
      let (s, t) | c.external = (Map.intersection (slotsOf c) (slotsOf d), Map.intersection (slotsOf d) (slotsOf c))
                 | otherwise = (nonZero $ slotsOf c, nonZero $ slotsOf d)
          slots = Map.keys $ Map.filter id $ Merge.merge (Merge.mapMissing $ \_ _ -> True) (Merge.mapMissing $ \_ _ -> True) (Merge.zipWithMatched $ \_ -> (/=)) s t
          diffs = [ "balance" | forceWord c.balance /= forceWord d.balance ]
            ++ [ "nonce" | c.nonce /= d.nonce ] ++ [ "code" | codeOf c /= codeOf d ]
            ++ [ "whether the storage is concrete" | isRight (stored c) /= isRight (stored d) ]
            ++ [ "slots " <> show (take 3 slots) <> " of " <> show (length slots) | not (null slots) ]
      in if null diffs then Nothing else Just [show a <> ": " <> d' | d' <- diffs]
