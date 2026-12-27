{-# LANGUAGE GADTs #-}

-- | Collects the breaks of a shard. Echidna's tests cannot serve for this: a
-- test is over after its first failure, but a handler that checks many
-- invariants can break each of them. So every call that fails an assertion is
-- looked at here, whatever the state of its test, and counts for the break
-- with its handler and reason. The tests, their shrinking and their output
-- stay as they are.
module Echidna.Cluster.Breaks
  ( newCollector
  , collectBreak
  , onlyFor
  , collectMissed
  , failedAssertion
  , failsAnAssertion
  , failedCall
  , describeFailure
  , lastOutcome
  , collectFalsified
  , acknowledgeBreak
  , sendAgain
  , hitTotals
  , localKey
  , breakSummary
  , handlerOf
  , selectorBytes
  , minimizeBreak
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.STM
import Control.DeepSeq (force)
import Control.Monad (foldM, unless, when)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.Reader (MonadIO, MonadReader, ask, asks, liftIO, runReaderT)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Sequence ((|>))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Vector qualified as V
import UnliftIO.Exception (tryAny)

import EVM.ABI (AbiType(..), AbiValue(..), Event(..), Indexed(..), decodeAbiValue)
import EVM.Dapp (DappInfo(..))
import EVM.Types hiding (Env)

import Echidna.ABI (encodeSig, hashSig, signatureCall)
import Echidna.Cluster.BreakKey
import Echidna.Cluster.Minimizer
import Echidna.Events (decodeRevertMsg)
import Echidna.Exec (execTx)
import Echidna.SymExec.Symbolic (forceBuf, forceWord)
import Echidna.Test (checkETest)
import Echidna.Types.Cluster
import Echidna.Types.Config (Env(..))
import Echidna.Types.Test (EchidnaTest(..), FailsOn(..), TestType(..), TestValue(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))
import Echidna.Unconfirmed (Dispute(..), askHevm, keepFirst)

-- | The tests are those of all handlers, also of the ones that this shard does
-- not generate: they can come with a sequence of another shard, or a corpus.
newCollector :: VM Concrete -> [EchidnaTest] -> ClusterConf -> IO BreakCollector
newCollector vm tests conf = do
  known <- newTVarIO mempty
  pending <- newTVarIO mempty
  toMinimize <- newTVarIO mempty
  pendingMinimized <- newTVarIO mempty
  executed <- newTVarIO 0
  replayed <- newTVarIO 0
  pure BreakCollector
    { shard = conf.shard, initialVm = vm
    , handlerTests = byFunction tests
    , anyAssertion = listToMaybe [ test | test <- tests, isAnyAssertion test ]
    , known, pending, toMinimize, pendingMinimized, executed, replayed }

byFunction :: [EchidnaTest] -> Map.Map (Addr, ByteString) EchidnaTest
byFunction tests = Map.fromList
  [ ((addr, selectorBytes (hashSig (encodeSig sig))), test) | test@EchidnaTest { testType = AssertionTest _ sig addr } <- tests ]

-- | To look at a call by this test, which may say more about what is a failure.
onlyFor :: EchidnaTest -> BreakCollector -> BreakCollector
onlyFor test collector = collector { handlerTests = byFunction [test] }

-- | The one test that looks for assertions in every other call.
isAnyAssertion :: EchidnaTest -> Bool
isAnyAssertion test = case test.testType of
  CallTest name _ -> name == "AssertionFailed(..)"
  _ -> False

handlerOf :: Tx -> Text
handlerOf tx = case tx.call of
  SolCall call -> encodeSig (signatureCall call)
  SolCalldata bytes -> "calldata " <> T.pack (show (BS.take 4 bytes))
  SolCreate _ -> "constructor"
  NoCall -> "wait"

selectorBytes :: FunctionSelector -> ByteString
selectorBytes (FunctionSelector w) = BS.pack [ fromIntegral (w `div` (256 ^ i)) | i <- [3, 2, 1, 0 :: Int] ]

-- | Look at an executed call; if it failed an assertion, report it or count it.
collectBreak
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => BreakCollector
  -> Maybe Text  -- ^ Who runs the sequence and what it is, if there are kinds of workers
  -> VM Concrete -- ^ Before the sequence
  -> [Expr Log]  -- ^ Logs of the call from before its revert was undone
  -> [Tx]        -- ^ The sequence up to this call
  -> Tx
  -> VM Concrete -- ^ After the call
  -> m ()
collectBreak collector how vm0 callLogs txs tx vm =
  failedAssertion collector callLogs tx vm >>= mapM_ (\(handler, failure) -> do
    known <- isKnown collector handler failure
    asks (.evm2) >>= \case
      -- A break that evm2 found is one only if hevm finds it too. A known
      -- one was checked when it was new, so it is only counted.
      Just evm2 | not known -> do
        env <- ask
        (hevm, answer) <- liftIO $ askHevm env vm0 txs $ \after -> failedAssertion collector after.logs tx after
        let name = "break in " <> T.unpack handler
            dispute cause hevmSays = liftIO $ keepFirst env evm2 Dispute
              { cause, says = ["evm2: " <> describeFailure failure, "hevm: " <> hevmSays], vm0, txs, hevm, fast = Nothing }
        case answer of
          Left why -> dispute ("hevm does not confirm the " <> name) why
          Right Nothing -> dispute ("hevm does not confirm the " <> name) "no failed assertion"
          Right (Just (handler', failure')) -> do
            unless (keyOf handler' failure' == keyOf handler failure) $
              dispute ("the " <> name <> " fails in hevm for another reason") (describeFailure failure')
            recordBreak collector how failure' handler' txs
      _ -> recordBreak collector how failure handler txs)

-- | Look at a call that ran in hevm because the engines differ. A break that is
-- new here is reported, and named.
collectMissed :: (MonadIO m, MonadReader Env m, MonadThrow m) => BreakCollector -> Maybe Text -> [Tx] -> VM Concrete -> m (Maybe String)
collectMissed collector how txs vm = failedAssertion collector vm.logs (last txs) vm >>= \case
  Nothing -> pure Nothing
  Just (handler, failure) -> do
    known <- isKnown collector handler failure
    unless known $ recordBreak collector how failure handler txs
    pure $ if known then Nothing else Just ("break in " <> T.unpack handler)

isKnown :: MonadIO m => BreakCollector -> Text -> FailedCall -> m Bool
isKnown collector handler failure = liftIO $ Map.member (keyOf handler failure) <$> readTVarIO collector.known

keyOf :: Text -> FailedCall -> BreakKey
keyOf handler failure = breakKey handler failure.reason failure.outcome

-- | Whether a call failed an assertion: the handler, and what says why.
failedAssertion
  :: (MonadIO m, MonadReader Env m, MonadThrow m)
  => BreakCollector -> [Expr Log] -> Tx -> VM Concrete -> m (Maybe (Text, FailedCall))
failedAssertion collector callLogs tx vm = case tx.call of
  NoCall -> pure Nothing
  _ -> case Map.lookup (tx.dst, BS.take 4 (forceBuf vm.state.calldata)) collector.handlerTests of
    Just test -> check' test
    Nothing -> maybe (pure Nothing) check' collector.anyAssertion
  where
  check' test = checkETest test vm >>= \case
    (BoolValue False, _) -> do
      dapp <- asks (.dapp)
      asserted <- failsAnAssertion test vm
      let failure = failedCall dapp callLogs vm
      pure $ Just (assertionHandler test, if asserted then failure else
        FailedCall { reason = Just $ "the invariant reverted: " <> fromMaybe failure.outcome failure.reason
                   , outcome = failure.outcome, logs = failure.logs })
    _ -> pure Nothing

  assertionHandler test = case test.testType of
    AssertionTest _ sig _ -> encodeSig sig
    _ -> handlerOf tx

-- | Of a call that fails this test: is it by an assertion, not by another revert?
failsAnAssertion :: (MonadIO m, MonadReader Env m, MonadThrow m) => EchidnaTest -> VM Concrete -> m Bool
failsAnAssertion test vm = case test.testType of
  AssertionTest OnAssertionOrRevert sig addr -> do
    (value, _) <- checkETest test { testType = AssertionTest OnAssertion sig addr } vm
    -- the end of the call too: a stored state has no events any more
    pure $ value == BoolValue False || "Panic(1)" `T.isPrefixOf` lastOutcome vm
  _ -> pure True

-- | Count a break, and report it if it is new here.
recordBreak :: MonadIO m => BreakCollector -> Maybe Text -> FailedCall -> Text -> [Tx] -> m ()
recordBreak collector foundHow failure handler txs = liftIO $ do
  now <- realToFrac <$> getPOSIXTime
  atomically $ do
    let
      key = breakKey handler failure.reason failure.outcome
      breakId = T.drop 2 . T.pack . show . keccak' . encodeUtf8 . T.pack $ show (collector.shard, handler, txs)
      -- the logs are read from the VM here, so that it can be dropped
      report = BreakReport
        { breakId, handler, reason = failure.reason, outcome = failure.outcome
        , logs = force failure.logs, foundAt = now, foundHow, txs }
      count k = KnownBreak { report = k.report, hits = k.hits + 1, lastAt = now }
    known <- readTVar collector.known
    if key `Map.member` known
      then writeTVar collector.known $! Map.adjust count key known
      else do
        writeTVar collector.known $! Map.insert key KnownBreak { report, hits = 1, lastAt = now } known
        modifyTVar' collector.pending $ Map.insert breakId report

-- | What this shard tells breaks apart by. Without a reason it goes by what
-- the call returned; two shards never do that.
localKey :: BreakReport -> BreakKey
localKey b = breakKey b.handler b.reason b.outcome

-- | A falsified test that is not about an assertion in a call: these fail once,
-- and their name says what failed.
collectFalsified :: MonadIO m => BreakCollector -> VM Concrete -> EchidnaTest -> m ()
collectFalsified collector vm test = case test.testType of
  PropertyTest name _ -> report name "the property does not hold"
  CallTest name _ | not (isAnyAssertion test) -> report name name
  _ -> pure ()
  where
    report name reason =
      recordBreak collector test.foundHow FailedCall { reason = Just reason, outcome = lastOutcome vm, logs = [] } name test.reproducer

-- | What the failure of a call says about its reason.
--
-- A suite emits AssertFail(reason) and then reverts. Echidna restores the state
-- from before the call, which drops the logs, so they have to be the ones from
-- before that; hevm keeps those of reverted calls. The last assertion event is
-- the one that ended the call. Without one, a revert text is the reason.
failedCall :: DappInfo -> [Expr Log] -> VM Concrete -> FailedCall
failedCall dapp callLogs vm = FailedCall
  { reason = listToMaybe (reverse (mapMaybe fst events)) <|> revertText
  , outcome = lastOutcome vm
  , logs = map snd events }
  where
  events = map describe (reverse callLogs)
  revertText = case vm.result of
    Just (VMFailure (Revert (ConcreteBuf bs))) | "\x08\xc3\x79\xa0" `BS.isPrefixOf` bs
      , AbiTuple vs <- decodeAbiValue (AbiTupleType (V.singleton AbiStringType)) (LBS.fromStrict (BS.drop 4 bs))
      , [AbiString s] <- V.toList vs -> Just (decodeUtf8Lenient s)
    _ -> Nothing
  -- the reason, if this event gives one, and the event as text
  describe :: Expr Log -> (Maybe Text, Text)
  describe = \case
    LogEntry _ bytes topics | topic:_ <- forceWord <$> topics
      , Just (Event name _ params) <- Map.lookup topic dapp.eventMap ->
          let types = [ t | (_, t, NotIndexed) <- params ]
              values = case decodeAbiValue (AbiTupleType (V.fromList types)) (LBS.fromStrict (forceBuf bytes)) of
                AbiTuple vs -> V.toList vs
                v -> [v]
              text = name <> "(" <> T.intercalate ", " (value <$> values) <> ")"
              isFailure = "Assert" `T.isPrefixOf` name && "Fail" `T.isInfixOf` name
              reason = case values of { [AbiString s] -> decodeUtf8Lenient s; _ -> text }
          in (if isFailure then Just reason else Nothing, text)
    LogEntry _ bytes topics ->
      (Nothing, "event " <> T.unwords (T.pack . show . forceWord <$> topics) <> " " <> T.pack (show (ByteStringS (forceBuf bytes))))
    other -> (Nothing, T.pack (show other))
  value = \case
    AbiString s -> T.pack (show (decodeUtf8Lenient s))
    v -> T.pack (show v)

describeFailure :: FailedCall -> String
describeFailure f = T.unpack $ "reason: " <> fromMaybe "none" f.reason <> ", end of the call: " <> f.outcome

lastOutcome :: VM Concrete -> Text
lastOutcome vm = case vm.result of
  Just (VMFailure (Revert (ConcreteBuf bs))) ->
    fromMaybe ("revert with " <> T.pack (show (BS.length bs)) <> " bytes") (decodeRevertMsg True bs)
  Just (VMFailure err) -> T.pack (show err)
  _ -> "no revert"

-- | The break is on the hub's disk, and may be one the hub wants minimized.
acknowledgeBreak :: BreakCollector -> Text -> Bool -> STM ()
acknowledgeBreak collector breakId minimize = do
  waiting <- readTVar collector.pending
  writeTVar collector.pending (Map.delete breakId waiting)
  when minimize $ mapM_ (\b -> modifyTVar' collector.toMinimize (|> b)) (Map.lookup breakId waiting)

-- | For a hub that does not know what the last one was told. What waits already
-- goes on waiting: breaks of another build are not among the known ones.
sendAgain :: BreakCollector -> STM ()
sendAgain collector = do
  known <- readTVar collector.known
  modifyTVar' collector.pending $ Map.union $ Map.fromList [ (k.report.breakId, k.report) | k <- Map.elems known ]

-- | How often each break was hit since this process started.
hitTotals :: BreakCollector -> STM [BreakHits]
hitTotals collector = do
  known <- readTVar collector.known
  pure [ BreakHits { group = groupId (reportKey k.report), hits = k.hits, lastAt = k.lastAt }
       | k <- Map.elems known, k.hits > 0 ]

breakSummary :: BreakCollector -> STM Text
breakSummary collector = do
  (withReason, without) <- Map.partitionWithKey (\key _ -> knownReason key) <$> readTVar collector.known
  pure $ "break groups: " <> T.pack (show (Map.size withReason))
    <> (if null without then "" else ", breaks with unknown reason: " <> T.pack (show (Map.size without)))

-- | Shorten the sequence of a break, so that its last call still does the same
-- and, run in hevm, fails for the same reason.
-- Returns the replayed calls. A failure is no loss, the full one is stored.
minimizeBreak :: Env -> ClusterConf -> BreakCollector -> BreakReport -> IO Int
minimizeBreak env conf collector report = do
  outcome <- tryAny $ flip runReaderT env $ do
    found <- runMinimizer conf.minimizerBudget collector.initialVm report.txs (length report.txs - 1)
    same <- case fst found of
      Shortened { txs } -> (==) <$> failureOf report.txs <*> failureOf txs
      NotMinimized _ -> pure True
    pure (found, same)
  case outcome of
    Right ((Shortened { txs, certificate }, used), True) -> used <$ atomically
      (modifyTVar' collector.pendingMinimized $ Map.insert report.breakId (txs, certificate))
    Right ((Shortened {}, used), False) -> pure used
    Right ((NotMinimized _, used), _) -> pure used
    Left _ -> pure conf.minimizerBudget
  where
  -- what breaks are told apart by; nothing if the last call fails no assertion
  failureOf txs = do
    vm <- foldM (\v t -> snd <$> execTx v t) collector.initialVm txs
    failure <- failedAssertion collector vm.logs (last txs) vm
    pure $ (\(handler, f) -> breakKey handler f.reason f.outcome) <$> failure
