{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
{-# LANGUAGE GADTs #-}

module Echidna.Test where

import Control.Monad.Catch (MonadThrow)
import Control.Monad.IO.Class (MonadIO)
import Control.Monad.Reader.Class (MonadReader, asks)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text (Text)
import Data.Text qualified as T
import Prelude hiding (Word)

import EVM.ABI (AbiValue(..), AbiType(..), encodeAbiValue, decodeAbiValue)
import EVM.Dapp (DappInfo)
import EVM.Types hiding (Env)

import Echidna.ABI
import Echidna.Events (Events, extractEvents, mayHaveFailed)
import Echidna.Exec
import Echidna.SymExec.Symbolic (forceBuf)
import Echidna.Types.Config
import Echidna.Types.Signature (SolSignature)
import Echidna.Types.Test
import Echidna.Types.Tx (Tx, TxConf(..), basicTx, TxResult(..), getResult)

--- | Possible responses to a call to an Echidna test: @true@, @false@, @REVERT@, and ???.
data CallRes = ResFalse | ResTrue | ResRevert | ResOther
  deriving (Eq, Show)

--- | Given a 'VMResult', classify it assuming it was the result of a call to an Echidna test.
classifyRes :: VMResult Concrete -> CallRes
classifyRes (VMSuccess b)
  | forceBuf b == encodeAbiValue (AbiBool True)  = ResTrue
  | forceBuf b == encodeAbiValue (AbiBool False) = ResFalse
  | otherwise                                    = ResOther
classifyRes Reversion = ResRevert
classifyRes _         = ResOther

getResultFromVM :: VM Concrete -> TxResult
getResultFromVM vm =
  case vm.result of
    Just r -> getResult r
    Nothing -> error "getResultFromVM failed"

-- | Keep only the VM fields needed by failure reporting.
compactVMForReport :: VM Concrete -> VM Concrete
compactVMForReport vm =
  vm { state = compactFrameState vm.state
     , frames = []
     , env = vm.env { contracts = compactContract <$> vm.env.contracts }
     , tx = vm.tx { subState = emptySubState, txReversion = mempty }
     , logs = []
     , pathsVisited = mempty
     , iterations = mempty
     , constraints = mempty
     , forks = mempty
     , keccakPreImgs = mempty
     }
  where
  compactFrameState st =
    st { stack = []
       , calldata = mempty
       , returndata = mempty
       }
  compactContract contract =
    contract { storage = ConcreteStore mempty
             , tStorage = ConcreteStore mempty
             , origStorage = ConcreteStore mempty
             }
  emptySubState =
    SubState [] [] mempty mempty [] mempty

createTest :: TestType -> EchidnaTest
createTest m = EchidnaTest Open m v [] Stop Nothing Nothing Nothing
  where v = case m of
              PropertyTest _ _     -> BoolValue True
              OptimizationTest _ _ -> IntValue minBound
              _                    -> NoValue

validateTestModeError :: String
validateTestModeError =
  "Invalid test mode (should be property, assertion, foundry, optimization, overflow, exploration or verification)"

validateTestMode :: String -> TestMode
validateTestMode s = case s of
  "property"     -> s
  "assertion"    -> s
  "foundry"      -> s
  "exploration"  -> s
  "overflow"     -> s
  "optimization" -> s
  "verification" -> s
  _              -> error validateTestModeError

isAssertionMode :: TestMode -> Bool
isAssertionMode "assertion" = True
isAssertionMode _           = False

isVerificationMode :: TestMode -> Bool
isVerificationMode "verification" = True
isVerificationMode _              = False

isExplorationMode :: TestMode -> Bool
isExplorationMode "exploration" = True
isExplorationMode _             = False

isPropertyMode :: TestMode -> Bool
isPropertyMode "property" = True
isPropertyMode _          = False

isFoundryMode :: TestMode -> Bool
isFoundryMode "foundry" = True
isFoundryMode _          = False

isOptimizationMode :: TestMode -> Bool
isOptimizationMode "optimization" = True
isOptimizationMode _               = False

createTests
  :: TestMode
  -> Bool
  -> [Text]
  -> Int
  -> Addr
  -> [SolSignature]
  -> [EchidnaTest]
createTests m td ts seqLen r ss = case m of
  "exploration" ->
    [createTest Exploration]
  "overflow" ->
    [createTest (CallTest "Integer (over/under)flow" checkOverflowTest)]
  "property" ->
    map (\t -> createTest (PropertyTest t r)) ts
  "optimization" ->
    map (\t -> createTest (OptimizationTest t r)) ts
  "assertion" ->
    map (\s -> createTest (AssertionTest OnAssertion s r))
        (filter (/= fallback) ss) ++ [createTest (CallTest anyAssertion checkAssertionTest)]
  "verification" ->
    map (\s -> createTest (AssertionTest OnAssertion s r)) (filter (/= fallback) ss)
  -- In foundry mode, seqLen distinguishes fuzz tests (seqLen == 1) from
  -- invariant tests (seqLen > 1), which determines how functions are filtered.
  "foundry" ->
    if seqLen == 1 then
      map (\s -> createTest (AssertionTest OnRevert s r))
        (filter (\(n, xs) -> T.isPrefixOf "test" n && not (null xs)) ss)
    else
      map (\s -> createTest (AssertionTest OnRevert s r))
          (filter (\(n, xs) -> T.isPrefixOf "invariant_" n || not (null xs)) ss)
  _ -> error validateTestModeError
  ++ (if td then [sdt, sdat] else [])
  where
  sdt = createTest (CallTest "Target contract is not self-destructed" $ checkSelfDestructedTarget r)
  sdat = createTest (CallTest "No contract can be self-destructed" checkAnySelfDestructed)

  {-
updateOpenTest
  :: EchidnaTest
  -> [Tx]
  -> (TestValue, VM Concrete, TxResult)
  -> EchidnaTest
updateOpenTest test txs (BoolValue False, vm, r) =
  test { Test.state = Large 0, reproducer = txs, vm = Just vm, result = r }
updateOpenTest test _   (BoolValue True, _, _) =
  test
updateOpenTest test txs (IntValue v', vm, r) =
  if v' > v then
    test { reproducer = txs
         , value = IntValue v'
         , vm = Just vm
         , result = r }
  else
    test
  where
    v = case test.value of
          IntValue x -> x
          _          -> error "Invalid type of value for optimization"
updateOpenTest _ _ _ = error "Invalid type of test"
-}

-- | Given a 'SolTest', evaluate it and see if it currently passes.
checkETest
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => EchidnaTest
  -> VM Concrete
  -> m (TestValue, VM Concrete)
checkETest = checkETestWith execTx

-- | The same with another way to run the calls of property and optimization tests.
checkETestWith
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => RunCall m
  -> EchidnaTest
  -> VM Concrete
  -> m (TestValue, VM Concrete)
checkETestWith run test vm = case test.testType of
  Exploration -> pure (BoolValue True, vm) -- These values are never used
  PropertyTest n a -> checkProperty run vm n a
  OptimizationTest n a -> checkOptimization run vm n a
  AssertionTest OnRevert n a -> checkFoundryAssertion vm n a
  AssertionTest failsOn n a -> checkStatefulAssertion failsOn vm n a
  CallTest _ f -> checkCall vm f

type RunCall m = VM Concrete -> Tx -> m (VMResult Concrete, VM Concrete)

-- | Given a property test, evaluate it and see if it currently passes.
checkProperty
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => RunCall m
  -> VM Concrete
  -> Text
  -> Addr
  -> m (TestValue, VM Concrete)
checkProperty run vm f a = do
  case vm.result of
    Just (VMSuccess _) -> do
      TestConf{classifier, testSender} <- asks (.cfg.testConf)
      vm' <- runTx run vm f testSender a
      pure (BoolValue (classifier f vm'), vm')
    _ -> pure (BoolValue True, vm) -- These values are never used

runTx
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => RunCall m
  -> VM Concrete
  -> Text
  -> (Addr -> Addr)
  -> Addr
  -> m (VM Concrete)
runTx run vm f s a = do
  -- Our test is a regular user-defined test, we exec it and check the result
  g <- asks (.cfg.txConf.propGas)
  (_, vm') <- run vm $ basicTx f [] (s a) a g (0, 0)
  pure vm'

--- | Extract a test value from an execution.
getIntFromResult :: Maybe (VMResult Concrete) -> TestValue
getIntFromResult (Just (VMSuccess b)) =
  let bs = forceBuf b
  in case decodeAbiValue (AbiIntType 256) $ LBS.fromStrict bs of
    AbiInt 256 n -> IntValue n
    _ -> error ("invalid decode of int256: " ++ show bs)
getIntFromResult _ = IntValue minBound

-- | Given a property test, evaluate it and see if it currently passes.
checkOptimization
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => RunCall m
  -> VM Concrete
  -> Text
  -> Addr
  -> m (TestValue, VM Concrete)
checkOptimization run vm f a = do
  TestConf _ s <- asks (.cfg.testConf)
  vm' <- runTx run vm f s a
  pure (getIntFromResult vm'.result, vm')

-- | Whether an assertion failed in the last call, whatever function it called.
assertionFailed :: DappInfo -> VM Concrete -> Bool
assertionFailed dappInfo vm = eventFailure || isAssertionFailure
  where
  events = extractEvents False dappInfo vm
  eventFailure = mayHaveFailed dappInfo vm && (checkAssertionEvent events || checkPanicEvent "1" events)
  -- Whether the last transaction executed opcode 0xfe, meaning an assertion failure.
  isAssertionFailure = case vm.result of
    Just (VMFailure (UnrecognizedOpcode 0xfe)) -> True
    Just (VMFailure (Revert (ConcreteBuf msg))) -> or [ text `BS.isPrefixOf` BS.drop at msg | (at, text) <- failedOutputs ]
    _ -> False

-- | Whether a function that returns a bool returned false.
isFalse :: BS.ByteString -> Bool
isFalse = (== BS.replicate 32 0)

-- | What a call reverts with when an assertion failed, and so many bytes from the start.
failedOutputs :: [(Int, BS.ByteString)]
failedOutputs =
  [ (0, "\x4e\x48\x7b\x71" <> BS.replicate 31 0 <> "\x01") -- Panic(1)
  , (4+32+32, "assertion failed") -- selector + offset + length, then the text of Error(string)
  ]

checkStatefulAssertion
  :: (MonadReader Env m, MonadThrow m)
  => FailsOn
  -> VM Concrete
  -> SolSignature
  -> Addr
  -> m (TestValue, VM Concrete)
checkStatefulAssertion failsOn vm sig addr = do
  dappInfo <- asks (.dapp)
  let
    -- Whether the last transaction called the function `sig`.
    isCorrectFn =
      BS.isPrefixOf (BS.take 4 (abiCalldata (encodeSig sig) mempty))
                    (forceBuf vm.state.calldata)
    -- Whether the last transaction executed a function on the contract `addr`.
    isCorrectAddr = LitAddr addr == vm.state.codeContract
    isCorrectTarget = isCorrectFn && isCorrectAddr
    -- Test always passes if it doesn't target the last executed contract and function.
    -- Otherwise it passes if it doesn't cause an assertion failure.
    -- fuzzing/test_case_property_provider.go:100-123 of Medusa
    isRevertOrFalse = case vm.result of
      Just (VMFailure _) -> True
      Just (VMSuccess (ConcreteBuf returned)) -> isFalse returned
      _ -> False
    reverted = case vm.result of
      Just (VMFailure AssumeCheatFailed) -> False
      Just (VMFailure _) -> True
      _ -> False
    -- The target comes last, it takes a hash.
    isFailure = (assertionFailed dappInfo vm || case failsOn of
      OnAssertionOrRevert -> reverted
      OnRevertOrFalse -> isRevertOrFalse
      _ -> False) && isCorrectTarget
  pure (BoolValue (not isFailure), vm)

checkFoundryAssertion
  :: (MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> SolSignature
  -> Addr
  -> m (TestValue, VM Concrete)
checkFoundryAssertion vm sig addr = do
  let
    -- Whether the last transaction has any value
    hasValue = vm.state.callvalue /= Lit 0
    -- Whether the last transaction called the function `sig`.
    isCorrectFn =
      BS.isPrefixOf (BS.take 4 (abiCalldata (encodeSig sig) mempty))
                    (forceBuf vm.state.calldata)
    isAssertionFailure = case vm.result of
      -- vm.assume failures should not be treated as test failures
      Just (VMFailure AssumeCheatFailed) -> False
      Just (VMFailure (Revert _)) ->
        T.isPrefixOf "test" (fst sig) || T.isPrefixOf "invariant_" (fst sig)
      Just (VMFailure _) -> True
      _ -> False
    isCorrectAddr = LitAddr addr == vm.state.codeContract
    isCorrectTarget = isCorrectFn && isCorrectAddr
    isFailure = not hasValue && (isCorrectTarget && isAssertionFailure)
  pure (BoolValue (not isFailure), vm)

checkCall
  :: (MonadReader Env m, MonadThrow m)
  => VM Concrete
  -> (DappInfo -> VM Concrete -> TestValue)
  -> m (TestValue, VM Concrete)
checkCall vm f = do
  dappInfo <- asks (.dapp)
  pure (f dappInfo vm, vm)

-- | The name of the one test that looks for the event of a failed assertion in every call.
anyAssertion :: Text
anyAssertion = "AssertionFailed(..)"

isAnyAssertion :: EchidnaTest -> Bool
isAnyAssertion test = case test.testType of
  CallTest name _ -> name == anyAssertion
  _ -> False

checkAssertionTest :: DappInfo -> VM Concrete -> TestValue
checkAssertionTest dappInfo vm =
  let events = extractEvents False dappInfo vm
  in BoolValue $ null events || not (checkAssertionEvent events)

checkAssertionEvent :: Events -> Bool
checkAssertionEvent = any (T.isPrefixOf "AssertionFailed(")

checkSelfDestructedTarget :: Addr -> DappInfo -> VM Concrete -> TestValue
checkSelfDestructedTarget addr _ vm =
  let selfdestructs' = vm.tx.subState.selfdestructs
  in BoolValue $ LitAddr addr `notElem` selfdestructs'

checkAnySelfDestructed :: DappInfo -> VM Concrete -> TestValue
checkAnySelfDestructed _ vm =
  BoolValue $ null vm.tx.subState.selfdestructs

checkPanicEvent :: T.Text -> Events -> Bool
checkPanicEvent n = any (T.isPrefixOf ("Panic(" <> n <> ")"))

checkOverflowTest :: DappInfo -> VM Concrete-> TestValue
checkOverflowTest dappInfo vm =
  let es = extractEvents False dappInfo vm
  in BoolValue $ null es || not (checkPanicEvent "17" es)

-- | Reproduce a test saving VM snapshot after every transaction
reproduceTest
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => VM Concrete -- ^ Initial VM
  -> EchidnaTest
  -> m ([(Tx, VM Concrete)], VM Concrete)
reproduceTest vm0 test = do
  let txs = test.reproducer
  (results, vm) <- go vm0 [] txs
  (_, vm') <- checkETest test vm
  pure (results, vm')
  where
    go vm executedSoFar toExecute =
      case toExecute of
        [] -> pure ([], vm)
        tx:remainingTxs -> do
          (_, vm') <- execTx vm tx
          (remaining, _) <- go vm' (tx:executedSoFar) remainingTxs
          pure ((tx, vm') : remaining, vm')
