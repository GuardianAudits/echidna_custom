{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

module Echidna.Transaction where

import Control.Exception (throwIO)
import Control.Monad (join, when, zipWithM)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Random.Strict (MonadRandom, getRandomR, uniform)
import Control.Monad.Reader (MonadReader, ask)
import Control.Monad.State.Strict (MonadState, gets, modify', execState)
import Data.ByteString qualified as BS
import qualified Data.List.NonEmpty as NE
import Data.Map (Map, toList)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector qualified as V
import Optics.Core
import Optics.State.Operators

import Data.Text (Text)
import EVM (ceilDiv, initialContract, loadContract, resetState)
import EVM.ABI (abiValueType, AbiValue)
import EVM.FeeSchedule (FeeSchedule(..))
import EVM.Transaction (setupTx)
import EVM.Types hiding (Env, Gas, VMOpts(timestamp, gasprice))

import Echidna.ABI
import Echidna.Orphans.JSON ()
import Echidna.SourceMapping (lookupUsingCodehash)
import Echidna.SymExec.Symbolic (forceWord, forceAddr)
import Echidna.Types (ExecException(..), fromEVM, Gas)
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Core (Choose(..), Rules(..), ValueRule(..))
import Echidna.Types.Random
import Echidna.Types.Signature
  (SignatureMap, SolCall, ContractA)
import Echidna.Types.Tx
import Echidna.Types.World (MedusaFunctions(..), World(..))
import Echidna.Types.Campaign

hasSelfdestructed :: VM Concrete -> Addr -> Bool
hasSelfdestructed vm addr = LitAddr addr `elem` vm.tx.subState.selfdestructs

-- | If half a tuple is zero, make both halves zero. Useful for generating
-- delays, since block number only goes up with timestamp
level :: (Num a, Eq a) => (a, a) -> (a, a)
level (x, y) | x == 0 || y == 0 = (0, 0)
level x = x

getSignatures
  :: MonadRandom m
  => SignatureMap
  -> Maybe SignatureMap
  -> m SignatureMap
getSignatures hmm Nothing = pure hmm
getSignatures hmm (Just lmm) =
  -- once in a while, this will use the low-priority signature for the input generation
  usuallyVeryRarely hmm lmm

-- | One of the groups of functions, and the others to take when nothing in it can
-- be called. fuzzing/fuzzer_worker_sequence_generator.go:288-304: a view or the
-- fallback function has one of 1,000 calls.
medusaGroups :: MonadRandom m => World -> m [SignatureMap]
medusaGroups world = getRandomR (0, 999 :: Int) <&> \case
  0 -> groups.fallbacks : others
  1 -> groups.views : others
  _ -> others
  where
  groups = world.medusaFunctions
  others = [groups.changing, groups.views, groups.fallbacks]

-- | Generate a random 'Transaction' with either synthesis or mutation of dictionary entries.
genTx
  :: (MonadIO m, MonadRandom m, MonadState WorkerState m, MonadReader Env m)
  => World
  -> Map (Expr EAddr) Contract
  -> m Tx
genTx world deployedContracts = do
  env <- ask
  let txConf = env.cfg.txConf
  genDict <- gets (.genDict)
  sigMaps <- gets (.rules.choose) >>= \case
    AllAlike -> pure <$> getSignatures world.highSignatureMap world.lowSignatureMap
    MedusaChoice -> medusaGroups world
  sender <- rElem' world.senders
  allContracts <- firstCallable env sigMaps deployedContracts

  (addr, sigs) <- rElem' $ Set.fromList allContracts
  solCall <- genInteractionsM genDict sigs

  value <- genValueFor genDict txConf.maxValue world solCall
  ts <- genDelays genDict txConf
  pure $ Tx { call = SolCall solCall
            , src = sender
            , dst = addr
            , gas = txConf.txGas
            , gasprice = txConf.maxGasprice
            , value = value
            , delay = level ts
            }

genTxFromPrototype
  :: (MonadIO m, MonadRandom m, MonadState WorkerState m, MonadReader Env m)
  => World
  -> Map (Expr EAddr) Contract
  -> (Text, [Maybe AbiValue])
  -> m Tx
genTxFromPrototype world deployedContracts (pName, pArgs) = do
  env <- ask
  let txConf = env.cfg.txConf
  genDict <- gets (.genDict)
  sigMap <- getSignatures world.highSignatureMap world.lowSignatureMap
  sender <- rElem' world.senders
  allContracts <- callableContracts env sigMap deployedContracts

  -- Find contracts containing this function with matching arity
  let isMatch (_, sigs) = any (\(n, ts) -> n == pName && length ts == length pArgs) sigs
      matchingContracts = filter isMatch allContracts

  (dstAddr, solCall) <- if null matchingContracts
    then do
       -- Fallback if not found: random tx
       (addr, sigs) <- rElem' $ Set.fromList allContracts
       call <- genInteractionsM genDict sigs
       pure (addr, call)
    else do
       (addr, sigs) <- rElem' $ Set.fromList matchingContracts
       -- Pick the matching signature
       let matchingSigs = NE.filter (\(n, ts) -> n == pName && length ts == length pArgs) sigs
       (name, types) <- rElem (NE.fromList matchingSigs)

       -- Generate arguments
       let genArg (Just val) _ = pure val
           genArg Nothing t = genAbiValueM' genDict name 0 t

       vals <- zipWithM genArg pArgs types
       pure (addr, (name, vals))

  value <- genValueFor genDict txConf.maxValue world solCall
  ts <- genDelays genDict txConf
  pure $ Tx { call = SolCall solCall
            , src = sender
            , dst = dstAddr
            , gas = txConf.txGas
            , gasprice = txConf.maxGasprice
            , value = value
            , delay = level ts
            }

-- | The deployed contracts Echidna can call, each with its ABI. Throws when
-- none matches, since picking a target from an empty set would crash with
-- "Set.elemAt: index out of range".
callableContracts
  :: MonadIO m => Env -> SignatureMap -> Map (Expr EAddr) Contract -> m [ContractA]
callableContracts env sigMap = firstCallable env [sigMap]

-- | The same with the first of these maps for which there are any.
firstCallable
  :: MonadIO m => Env -> [SignatureMap] -> Map (Expr EAddr) Contract -> m [ContractA]
firstCallable env sigMaps deployedContracts = go sigMaps
  where
    go [] = liftIO $ throwIO $ NoCallableContracts (length deployedContracts)
    go (sigMap : others) = do
      matched <- liftIO $ catMaybes <$> mapM (toContractA sigMap) (toList deployedContracts)
      if null matched then go others else pure matched
    toContractA sigMap (addr, c) =
      fmap (forceAddr addr,) . snd <$> lookupUsingCodehash env.codehashMap c env.dapp sigMap

-- | The time and the blocks to wait before a call, by the rule of the worker.
genDelays :: MonadRandom m => GenDict -> TxConf -> m (W256, W256)
genDelays dict txConf = case dict.valueRule of
  EchidnaValues -> (,) <$> genDelay txConf.maxTimeDelay dict.dictValues
                       <*> genDelay txConf.maxBlockDelay dict.dictValues
  MedusaValues -> do
    -- fuzzing/fuzzer_worker_sequence_generator.go:349-367. Each block has a time
    -- of its own, so there are never more blocks than seconds.
    blocks <- medusaUpTo txConf.maxBlockDelay dict
    time <- medusaUpTo txConf.maxTimeDelay dict
    pure (time, if blocks <= time then blocks else if time == 0 then 0 else blocks `mod` time)

-- | The ether of a call, by the rule of the worker.
genValueFor :: MonadRandom m => GenDict -> W256 -> World -> SolCall -> m W256
genValueFor dict maxValue world call = case dict.valueRule of
  EchidnaValues -> genValue maxValue dict.dictValues world.payableSigs call
  -- fuzzing/fuzzer_worker_sequence_generator.go:311-315
  MedusaValues | signatureCall call `Set.member` world.payableInAbi -> medusaUpTo maxValue dict
               | otherwise -> pure 0

-- | An integer of 64 bits by Medusa's rule, up to a limit. What is above it is
-- wrapped around.
medusaUpTo :: MonadRandom m => W256 -> GenDict -> m W256
medusaUpTo limit dict = fromInteger . (`mod` (toInteger limit + 1)) <$> medusaInt dict Nothing False 64

selectorOf :: SolCall -> FunctionSelector
selectorOf = hashSig . encodeSig . signatureCall

genDelay :: MonadRandom m => W256 -> Set W256 -> m W256
genDelay mv ds
  | mv > 604800 = do
      longJump <- (== (0 :: Int)) <$> getRandomR (0, 3)
      if longJump
        then do
          bits <- getRandomR (1 :: Int, 31)
          let upper = min (toInteger mv) (2 ^ bits - 1)
          fromIntegral <$> getRandomR (0 :: Integer, upper)
        else join $ oftenUsually fromDictSmall randSmall
  | otherwise = join $ oftenUsually fromDict randValue
  where randValue = fromIntegral <$> getRandomR (0 :: Integer, fromIntegral mv)
        fromDict = (`mod` (mv + 1)) <$> rElem' ds
        randSmall = fromIntegral <$> getRandomR (0 :: Integer, 604800 :: Integer)
        fromDictSmall = (`mod` (604800 + 1)) <$> rElem' ds

genValue
  :: MonadRandom m
  => W256
  -> Set W256
  -> [FunctionSelector]
  -> SolCall
  -> m W256
genValue mv ds ps sc =
  if selectorOf sc `elem` ps then
    join $ oftenUsually fromDict randValue
  else
    -- once in a while, this will generate value in a non-payable function
    join $ usuallyVeryRarely (pure 0) randValue
  where
    randValue = fromIntegral <$> getRandomR (0 :: Integer, fromIntegral mv)
    fromDict = (`mod` (mv + 1)) <$> rElem' ds

-- | Check if a 'Transaction' is as \"small\" (simple) as possible (using ad-hoc heuristics).
canShrinkTx :: Tx -> Bool
canShrinkTx Tx { call, gasprice = 0, value = 0, delay = (0, 0) } =
  case call of
    SolCall (_, l) -> any canShrinkAbiValue l
    _ -> False
canShrinkTx _ = True

removeCallTx :: Tx -> Tx
removeCallTx t = Tx NoCall t.src t.dst 0 0 0 t.delay

-- | Given a 'Transaction', generate a random \"smaller\" 'Transaction', preserving origin,
-- destination, value, and call signature.
shrinkTx :: MonadRandom m => Tx -> m Tx
shrinkTx tx =
  let
    shrinkCall = case tx.call of
      SolCall sc -> SolCall <$> shrinkAbiCall sc
      _ -> pure tx.call
    lower 0 = pure 0
    lower x = (getRandomR (0 :: Integer, fromIntegral x)
                >>= (\r -> uniform [0, r]) . fromIntegral) -- try 0 quicker
    possibilities =
      [ do call' <- shrinkCall
           pure tx { call = call' }
      , do value' <- lower tx.value
           pure tx { Echidna.Types.Tx.value = value' }
      , do gasprice' <- lower tx.gasprice
           pure tx { Echidna.Types.Tx.gasprice = gasprice' }
      , do let (time, blocks) = tx.delay
           delay' <- join $ uniform [ (time,) <$> lower blocks
                                    , (,blocks) <$> lower time
                                    , (,) <$> lower time <*> lower blocks
                                    ]
           pure tx { delay = level delay' }
      ]
  in join $ usuallyRarely (join (uniform possibilities)) (pure $ removeCallTx tx)

mutateTx :: (MonadRandom m) => Bool -> Tx -> m Tx
mutateTx smallSteps tx@Tx{call = SolCall c} = do
  f <- oftenUsually skip mutate
  f c
  where mutate z = mutateAbiCall smallSteps z >>= \c' -> pure tx { call = SolCall c' }
        skip _ = pure tx
mutateTx _ tx = pure tx

-- | Change the values of a call of the corpus a little, by the rule of the
-- worker. A wait and raw calldata stay as they are, and so does the delay.
changeTx :: MonadRandom m => GenDict -> Tx -> m Tx
changeTx dict tx = case (dict.valueRule, tx.call) of
  (EchidnaValues, _) -> mutateTx dict.smallSteps tx
  (MedusaValues, SolCall call) -> (\changed -> tx { call = SolCall changed }) <$> mutateCallMedusa dict call
  (MedusaValues, _) -> pure tx

-- | Given a 'Transaction', set up some 'VM' so it can be executed. Effectively, this just brings
-- 'Transaction's \"on-chain\".
setupTx :: (MonadIO m, MonadState (VM Concrete) m) => Tx -> m ()
setupTx = setupTxAs Nothing

-- | 'setupTx' for a call with this calldata. It does not look at the function and
-- the arguments then: to decode and encode them takes about as long as a cheap
-- call runs.
setupTxAs :: (MonadIO m, MonadState (VM Concrete) m) => Maybe BS.ByteString -> Tx -> m ()
setupTxAs Nothing tx@Tx{call = NoCall} = fromEVM $ do
  resetState
  modify' $ \vm -> vm
    { state = vm.state
    , block = advanceBlock vm.block tx.delay
    }

setupTxAs known tx@Tx{call} = fromEVM $ do
  resetState
  modify' $ \vm -> let !accessed = subState vm in vm
    { result = Nothing
    , state = vm.state
                 { gas = tx.gas
                 , caller = LitAddr (fromIntegral tx.src)
                 , callvalue = Lit tx.value
                 }
    , block = advanceBlock vm.block tx.delay
    -- vm.record() state lives in TxState so reverted frames keep it, but it must
    -- still end with the transaction; otherwise a record() during setup keeps
    -- every later SLOAD/SSTORE of the campaign in memory.
    , tx = vm.tx { gasprice = tx.gasprice
                 , origin = LitAddr tx.src
                 , subState = accessed
                 , recordingStorageAccesses = False
                 , recordedStorageReads = []
                 , recordedStorageWrites = []
                 }
    }
  when isCreate $ do
    #env % #contracts % at (LitAddr tx.dst) .=
      Just (initialContract (InitCode calldata mempty) & set #balance (Lit tx.value))
    modify' $ execState $ loadContract (LitAddr tx.dst)
    #state % #code .= RuntimeCode (ConcreteRuntimeCode calldata)
  when isCall $ do
    incrementBalance
    modify' $ execState $ loadContract (LitAddr tx.dst)
    #state % #calldata .= ConcreteBuf calldata
  modify' $ \vm ->
    let intrinsicGas = txGasCost vm.block.schedule isCreate calldata
        burned = min intrinsicGas vm.state.gas
        -- This might not be 100% accurate (it does not revert the balance transfers)
        -- but Echidna resets the vm on revert so it should not make a difference
        reversionState = EVM.Transaction.setupTx vm.tx.origin vm.block.coinbase vm.tx.gasprice vm.tx.gaslimit vm.env.contracts
    in vm & #state % #gas %!~ subtract burned
          & #burned %!~ (+ burned)
          & #tx % #txReversion !~ reversionState
  where
    incrementBalance = #env % #contracts % ix (LitAddr tx.dst) % #balance %= (\v -> Lit $ forceWord v + tx.value)
    encode (n, vs) = abiCalldata (encodeSig (n, abiValueType <$> vs)) $ V.fromList vs
    isCall = isJust known || case call of
      SolCall _ -> True
      SolCalldata _ -> True
      _ -> False
    isCreate = isNothing known && case call of
      SolCreate _ -> True
      _ -> False
    calldata = flip fromMaybe known $ case call of
      SolCreate bc -> bc
      SolCall cd -> encode cd
      SolCalldata cd -> cd
    -- evm2 never looks at it, so it must not refer to the 'VM' before the call
    subState vm = let
        !coinbase = vm.block.coinbase
        initialAccessedAddrs = Set.fromList $
            [LitAddr tx.src, LitAddr tx.dst, coinbase]
          ++ fmap LitAddr ([1..0x11] ++ [0x100]) -- precompile addresses
        touched = if isCreate then [LitAddr tx.src] else [LitAddr tx.src, LitAddr tx.dst]
      in SubState mempty touched initialAccessedAddrs mempty mempty mempty

advanceBlock :: Block -> (W256, W256) -> Block
advanceBlock blk (t,b) =
  blk { timestamp = Lit (forceWord blk.timestamp + t)
      , number = Lit (forceWord blk.number + b) }

-- | Calculate transaction gas cost for Echidna Tx
-- Adapted from HEVM's txGasCost function
txGasCost :: FeeSchedule Gas -> Bool -> BS.ByteString -> Gas
txGasCost fs isCreate calldata = baseCost + zeroCost + nonZeroCost
  where
    zeroBytes = BS.count 0 calldata
    nonZeroBytes = BS.length calldata - zeroBytes
    baseCost = fs.g_transaction
      + (if isCreate then fs.g_txcreate + initcodeCost else 0)
    zeroCost = fs.g_txdatazero * fromIntegral zeroBytes
    nonZeroCost = fs.g_txdatanonzero * fromIntegral nonZeroBytes
    initcodeCost = fs.g_initcodeword * fromIntegral (ceilDiv (BS.length calldata) 32)
