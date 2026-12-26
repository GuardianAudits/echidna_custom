{-# LANGUAGE DeriveAnyClass #-}

-- | Shorten a call sequence to the calls its last call needs, with a proof.
--
-- Echidna's corpus keeps whole sequences although few of their calls matter.
-- Given an initial VM, a sequence and a target call in it, 'minimizeSequence'
-- removes calls before the target and returns the
-- shorter sequence with a 'Certificate' only if fresh replays of both
-- sequences agree.
--
-- Arguments, senders, values and delays of the calls that stay never change. A
-- removed call leaves its delay behind as a 'NoCall'. With 'TargetResult' these
-- waits are removed too if the target does not need them.
--
-- == What a certificate says
--
-- With 'TargetResult', the default: executed from the same initial VM, the
-- target call does exactly the same after the full and after the shorter
-- sequence. Same result kind (success, revert, or the exact failure), same
-- return or revert data, same logs (address, topics, data, order; also those
-- of frames that reverted), if it succeeds the same self-destructed contracts,
-- and the same complete set of coverage points. This is established by executing
-- both and comparing bytes; nothing is inferred. Coverage points belong to one
-- build and its settings: elsewhere the same call may have other ones.
--
-- It does /not/ say that the state is the same before or after the target, so
-- calls made afterwards may behave differently. That includes property and
-- optimization tests, which Echidna runs on the state after a call: use
-- 'StrictState' for those. The certificate lists how the states differ.
--
-- With 'StrictState', in addition: the state before the target and the state
-- after it are equal, byte by byte, in every field that can influence a later
-- transaction. "Echidna.Minimize.State" defines that and gives the reason for
-- everything it leaves out.
--
-- Both rest on the EVM interpreter being deterministic and on the outside world
-- standing still. The full sequence is replayed twice, which finds some
-- violations but proves neither. If the campaign runs in evm2, the search and
-- the first of these replays run the calls before the target in evm2 as well;
-- the target, and everything a certificate rests on, always runs in hevm. In particular, all replays take the answers of
-- the RPC from the session's cache, so an RPC that answers differently the next
-- time, or on another host, goes unnoticed: a host that receives a sequence has
-- to replay it. There is no certificate if the sequence runs an FFI command
-- (replays stop before running it) or if the RPC fork is not pinned to a block.
-- Environment variables ('ReadEnv') are constant: nothing in Echidna sets one in
-- its own process. Artifacts ('GetCode') are read from disk and assumed not to
-- be rebuilt during the campaign. The certificate names the kinds of queries
-- that occurred.
module Echidna.Minimize
  ( Criterion(..)
  , MinimizeOutcome(..)
  , Certificate(..)
  , StateDiff(..)
  , minimizeSequence
  , minimizeSequenceWith
  , verifyMinimized
  , verifyMinimizedWith
  , targetCoverage
  , findingCalls
  , findingStates
  , initialStateHash
    -- * For tests and measurements
  , SearchReport(..)
  , minimizeWithReport
  , minimizeInterrupted
  , Mask
  , checkMinimized
  , checkInterrupted
  , compareStates
  , compareOutcomes
  ) where

import Control.Exception (SomeAsyncException(..), SomeException, evaluate, fromException, throwIO, try)
import Control.Monad (foldM, forM, unless, void, when)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.Except (ExceptT(..), runExceptT, throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Reader (MonadReader, ask)
import Data.Aeson (FromJSON, ToJSON, encode)
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.IORef
import Data.List (sortOn)
import Data.Map qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector qualified as V
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)
import GHC.Generics (Generic)

import EVM.Types (VM(..), VMType(..))

import Echidna.Minimize.Replay
import Echidna.Minimize.Search
import Echidna.Minimize.State
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Coverage.PointId (CoveragePointId)
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (Tx(..), TxConf(..))

-- | What has to be equal between the full and the shorter run.
data Criterion
  = TargetResult -- ^ everything the target call does
  | StrictState  -- ^ that, and the whole state before and after it
  deriving (Eq, Ord, Show, Generic, ToJSON, FromJSON)

data MinimizeOutcome
  = Minimized { minimizedTxs :: [Tx], certificate :: Certificate } -- ^ ends with the target call
  | NotDeterministic Text -- ^ two replays of the full sequence differ
  | MinimizeFailed Text   -- ^ no proof is possible, and why
  deriving (Show)

-- | How the state differs between the full and the shorter run.
data StateDiff = StateDiff
  { harnessSlots :: Int     -- ^ storage slots of the contract under test
  , otherSlots :: Int       -- ^ storage slots of every other contract
  , otherContracts :: Int   -- ^ contracts besides the harness that differ in anything
  , otherFields :: Int      -- ^ balances, nonces, code, block and cheatcode state
  , unsure :: Int
    -- ^ How many of these are slots whose fork value is not known, because they
    -- were written without being read: they may have been given the fork's own
    -- value. 'StrictState' fetches those values first.
  , examples :: [Text]
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | Built only by the final check, from fresh replays. All hashes are keccak256
-- of the bytes that were compared.
data Certificate = Certificate
  { criterion :: Criterion
  , statement :: Text            -- ^ the claim in words, and its limit
  , fullLength :: Int            -- ^ real calls up to the target, not counting 'NoCall's
  , minimizedLength :: Int
  , replayedCalls :: Int         -- ^ real calls executed for all of this
  , onlyMinimal :: Bool
    -- ^ In one complete pass no single call could be removed and, with
    -- 'TargetResult', no single wait either. A wait may be longer than needed.
    -- False if the budget ran out, or if only the check was run.
  , fullWait, minimizedWait :: (Integer, Integer)
    -- ^ seconds and blocks that pass before the target's own delay
  , fullSequenceHash, minimizedSequenceHash :: Text -- ^ of the JSON, delays included
  , initialStateHash :: Maybe Text
    -- ^ as 'Echidna.Minimize.initialStateHash'; 'Nothing' if it depends on fork
    -- values that are not known. Only 'StrictState' asks the RPC for them.
  , preStateHash, postStateHash :: Maybe Text
    -- ^ before and after the target. Only for 'StrictState': the states are
    -- not compared otherwise, and hashing them costs as much as many replays.
  , resultHash :: Text           -- ^ result kind, data, and what the test checks read
  , logsHash :: Text
  , coverageHash :: Text
  , coveragePoints :: Int
  , fullGas, minimizedGas :: Word64
    -- ^ gas the target burned. Not part of either criterion: on a fork it
    -- depends on which slots were loaded before.
  , preStateDiff, postStateDiff :: StateDiff
  , queries :: [Text]            -- ^ kinds of outside queries during the replays
  , forkBlock :: Maybe Word64
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

statementOf :: Criterion -> (Integer, Integer) -> (Integer, Integer) -> Text
statementOf criterion (t, b) (t', b') = case criterion of
  TargetResult -> "Executed from the same initial state, the target call has the same result, return or revert data, \
    \logs (including logs of reverted frames), self-destructed contracts (compared if it succeeds) and complete set of \
    \coverage points after the full and after the minimized sequence. The state before and after it may differ as listed. Equal outcome of the target does not mean \
    \equal behaviour of calls made afterwards, which includes property and optimization tests."
    <> (if (t, b) == (t', b') then "" else
      " Waiting time was removed as well: before the target, " <> showT t' <> " of " <> showT t <> " seconds and "
        <> showT b' <> " of " <> showT b <> " blocks pass.")
    <> limits
  StrictState -> "Executed from the same initial state, the full and the minimized sequence reach the same state before \
    \the target call, the target call has the same result, return or revert data, logs (including logs of reverted \
    \frames), self-destructed contracts and complete set of coverage points, and the state after it is the same."
    <> limits
  where
  limits = " The coverage points are those of this build and these settings. Equal replays do not prove that execution is \
    \deterministic, and answers from outside (RPC) were taken from one cache: other answers elsewhere would not have shown."

-- | Shorten the sequence before the target, preserving 'TargetResult'.
minimizeSequence
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => Int         -- ^ budget in replayed calls
  -> VM Concrete -- ^ initial VM
  -> [Tx]        -- ^ full sequence
  -> Int         -- ^ index of the target call; what follows it is ignored
  -> m MinimizeOutcome
minimizeSequence = minimizeSequenceWith TargetResult

-- | The budget covers everything: two replays of the full sequence first, the
-- final check with one more, and the search in between. If the final check
-- rejects a search result, a longer candidate is checked instead, which is the
-- only way to exceed the budget.
minimizeSequenceWith
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => Criterion -> Int -> VM Concrete -> [Tx] -> Int -> m MinimizeOutcome
minimizeSequenceWith criterion budget vm txs ix = fst <$> minimizeWithReport criterion budget vm txs ix

-- | Check a shorter sequence without trusting whoever made it. 'Left' says
-- what is wrong with it. The full sequence is replayed twice.
verifyMinimized
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => VM Concrete -- ^ initial VM
  -> [Tx]        -- ^ full sequence
  -> Int         -- ^ index of the target call
  -> [Tx]        -- ^ shorter sequence, ending with the target call
  -> m (Either Text Certificate)
verifyMinimized = verifyMinimizedWith TargetResult

verifyMinimizedWith
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => Criterion -> VM Concrete -> [Tx] -> Int -> [Tx] -> m (Either Text Certificate)
verifyMinimizedWith criterion vm txs ix short = do
  env <- ask
  liftIO $ checkMinimized noMask env criterion 2 vm txs ix short

-- | The coverage points the last call of the sequence touches, whether or not
-- the campaign has seen them. FFI commands run, as they do in the campaign. A
-- result point is also reported for every
-- executed pc (the 'Stop' bit), as in the coverage maps.
targetCoverage
  :: (MonadIO m, MonadThrow m, MonadReader Env m) => VM Concrete -> [Tx] -> m [CoveragePointId]
targetCoverage vm txs = do
  env <- ask
  liftIO $ case splitLast txs of
    Nothing -> pure []
    Just (before, target) -> do
      qs <- newQueriesWithFFI
      env' <- privateEnv env
      run <- replayFresh env' qs vm before target
      pure (Set.toAscList (coveragePointSet run.outcome.coverage))

-- | For each wanted coverage point, the first call of the sequence that touches
-- it, grouped by the index of the call. Points no call touches are left out.
-- Replays the sequence once, up to the last call it needs; FFI commands run.
findingCalls
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => VM Concrete -> [Tx] -> Set CoveragePointId -> m [(Int, [CoveragePointId])]
findingCalls vm0 txs wanted0 = do
  env <- ask
  liftIO $ do
    qs <- newQueriesWithFFI
    env' <- privateEnv env
    let
      go (vm, wanted, found) (i, tx)
        | Set.null wanted = pure (vm, wanted, found)
        | isReal tx = do
            (_, vm') <- execPrivate env' qs vm tx
            -- what earlier calls covered is not wanted any more
            new <- coveredOf env' wanted
            pure ( compactVM vm', wanted `Set.difference` new
                 , if Set.null new then found else (i, Set.toAscList new) : found )
        | otherwise = do
            (_, vm') <- execPrivate env' qs vm tx
            pure (vm', wanted, found)
    (_, _, found) <- foldM go (vm0, wanted0, []) (zip [0..] txs)
    pure (reverse found)

-- | The same for calls whose state before is known, so that nothing else has to
-- be replayed. The calls are in the order of the sequence.
findingStates
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => [(Int, VM Concrete, Tx)] -> Set CoveragePointId -> m [(Int, [CoveragePointId])]
findingStates calls wanted0 = do
  env <- ask
  liftIO $ do
    qs <- newQueriesWithFFI
    env' <- privateEnv env
    let
      go _ [] = pure []
      go wanted ((i, vm, tx) : rest)
        | Set.null wanted = pure []
        | otherwise = do
            void $ execPrivate env' qs vm tx
            new <- coveredOf env' wanted
            (if Set.null new then id else ((i, Set.toAscList new) :)) <$> go (wanted `Set.difference` new) rest
    go wanted0 calls

-- | A hash of everything in the VM that can influence a transaction. Hosts that
-- deployed the same build at the same fork block get the same hash, whatever
-- each has loaded from the RPC: values equal to the fork's are left out. 'Left'
-- if there is no such hash, which must not count as a match.
initialStateHash :: (MonadIO m, MonadReader Env m) => VM Concrete -> m (Either Text Text)
initialStateHash vm = do
  env <- ask
  liftIO . guardedText "the initial state could not be read" $ resolveBaseline env strictSeconds [vm] >>= \case
    False -> pure $ Left "the RPC did not answer in time for the initial state"
    True -> do
      base <- readBaseline env
      pure $ maybe (Left "the initial state is not concrete") (Right . hashBytes) (serialize (canonicalState base vm))

-- | How long to wait for fork values that a comparison or the hash of a state
-- needs. They are fetched once per campaign.
strictSeconds :: Int
strictSeconds = 120

showT :: Show a => a -> Text
showT = T.pack . show

splitLast :: [a] -> Maybe ([a], a)
splitLast xs = case reverse xs of { [] -> Nothing; y : ys -> Just (reverse ys, y) }

-- | A replay from scratch: only the campaign's execution function, no state
-- kept from elsewhere, no shortcuts.
data FreshRun = FreshRun
  { before :: VM Concrete
  , outcome :: Outcome
  , waits :: [Wait]
    -- ^ the delay each item before the target really applied
  }

replayFresh :: Env -> Queries -> VM Concrete -> [Tx] -> Tx -> IO FreshRun
replayFresh env qs vm0 txs target = do
  (before, waits) <- go vm0 [] txs
  outcome <- runTarget env qs before target
  pure FreshRun { before, outcome, waits }
  where
  go vm waits [] = pure (vm, reverse waits)
  go vm waits (tx : rest) = do
    (_, vm') <- execPrivate env qs vm tx
    go vm' (appliedDelay vm tx : waits) rest

-- | First difference between two states, in words.
compareStates :: Mask -> Baseline -> Text -> (Text, VM Concrete) -> (Text, VM Concrete) -> Either Text ()
compareStates mask base what (nameA, a) (nameB, b) =
  case differences mask (canonicalState base a) (canonicalState base b) of
    [] -> Right ()
    d : _ -> Left $ what <> " differs: " <> ppDifference nameA nameB d

-- | First difference between what two executions of the target did.
compareOutcomes :: Mask -> (Text, Outcome) -> (Text, Outcome) -> Either Text ()
compareOutcomes mask (nameA, a) (nameB, b) =
  case differences mask (callEntries a) (callEntries b) of
    d : _ -> Left $ "outcome of the target call differs: " <> ppDifference nameA nameB d
    [] | mask coverageKey || a.coverage == b.coverage -> Right ()
       | otherwise -> Left $ "outcome of the target call differs: CallCoverage: " <> onlyIn nameA a b <> ", " <> onlyIn nameB b a
  where
  onlyIn name x y =
    let extra = Set.difference (coveragePointSet x.coverage) (coveragePointSet y.coverage)
    in T.pack (show (Set.size extra)) <> " points only in " <> name
       <> maybe "" (\p -> " (first: " <> T.pack (show p) <> ")") (Set.lookupMin extra)

coverageKey :: Key
coverageKey = Key 0 Nothing CallCoverage 0

-- | Result, logs and observed parts, in canonical order.
callEntries :: Outcome -> Entries
callEntries o = resultEntries o.result ++ logEntries o.logs ++ observedEntries o.after

-- | The checker. The mask is there for the mutation tests; anything but
-- 'noMask' proves nothing.
checkMinimized
  :: Mask -> Env -> Criterion
  -> Int -- ^ how often to replay the full sequence
  -> VM Concrete -> [Tx] -> Int -> [Tx] -> IO (Either Text Certificate)
checkMinimized = checkInterrupted (pure ())

-- | Runs an action before every replay of the full sequence but the first, so
-- that a test can change what the replays see.
checkInterrupted
  :: IO () -> Mask -> Env -> Criterion -> Int
  -> VM Concrete -> [Tx] -> Int -> [Tx] -> IO (Either Text Certificate)
checkInterrupted between mask env0 criterion fullRuns vm txs ix short =
  newIORef (0, 0) >>= \times -> checkTimed times between Nothing mask env0 criterion fullRuns vm txs ix short

-- | Also adds up the seconds spent on replays with their comparison, and on
-- the rest: hashing and describing the states. What the target did in an
-- earlier replay, after calls in evm2, has to be the same again.
checkTimed
  :: IORef (Double, Double) -> IO () -> Maybe Outcome -> Mask -> Env -> Criterion -> Int
  -> VM Concrete -> [Tx] -> Int -> [Tx] -> IO (Either Text Certificate)
checkTimed times between earlier mask env0 criterion fullRuns vm txs ix short = guardedText "a replay failed" $ runExceptT $ do
  started <- liftIO getMonotonicTime
  (full, target) <- ExceptT . pure $ splitTarget txs ix
  shortInit <- case splitLast short of
    Just (i, t) | t == target -> pure i
    _ -> throwError "the minimized sequence does not end with the target call"
  unless (filter isReal shortInit `isSubsequence` filter isReal full) $
    throwError "the minimized sequence is not the full one with calls removed"
  ExceptT . pure $ pinned env0
  env <- liftIO $ privateEnv env0
  qs <- liftIO newQueries
  runs <- liftIO . forM [1 .. max 1 fullRuns] $ \n -> do
    when (n > 1) between
    replayFresh env qs vm full target
  shortRun <- liftIO $ replayFresh env qs vm shortInit target
  seen <- liftIO $ readQueries qs
  let
    strict = criterion == StrictState
    withinLimits tx = fst tx.delay <= env.cfg.txConf.maxTimeDelay && snd tx.delay <= env.cfg.txConf.maxBlockDelay
    reached = concat [ [r.before, r.outcome.after] | r <- shortRun : runs ]
    resolve seconds = liftIO . fmap (either (const False) id) . trySync . resolveBaseline env seconds
  -- Values that stay unknown count as different, so this cannot hide anything.
  when strict $ void (resolve strictSeconds (vm : reached))
  base <- liftIO $ readBaseline env
  fullRun <- case runs of
    r : again -> do
      ExceptT . pure $ mapM_ (sameRun mask base ("full", r) . ("again",)) again
      -- a target that runs nothing leaves what the call before it left, and the
      -- search does not keep that
      let leftOver k = k.field == CallObserved
      ExceptT . pure $ mapM_ (compareOutcomes (\k -> mask k || leftOver k) ("full", r.outcome) . ("after calls in evm2",)) earlier
      pure r
    [] -> throwError "no replay of the full sequence"
  let states name get = compareStates mask base name ("full", get fullRun) ("minimized", get shortRun)
  ExceptT . pure $ if strict then states "state before the target" (.before) else Right ()
  ExceptT . pure $ compareOutcomes mask ("full", fullRun.outcome) ("minimized", shortRun.outcome)
  ExceptT . pure $ if strict then states "state after the target" (.outcome.after) else Right ()
  unless (all withinLimits (filter (not . isReal) shortInit)) $
    throwError "the minimized sequence has a wait longer than the campaign generates"
  unless (waitsRemoved criterion (zip full fullRun.waits) shortInit) $
    throwError $ "the minimized sequence waits " <> (if strict then "" else "longer or ") <> "elsewhere than the full one"
  -- What was compared above entry by entry is compared once more as bytes, and
  -- those bytes are what the hashes are of.
  let
    bytesOf what es = maybe (throwError (what <> " is not concrete")) pure (serialize es)
    unmasked = not . any mask
    same what a b keys = unless (a == b || not (unmasked keys)) $ throwError (what <> " differs in its bytes")
    results o = resultEntries o.result ++ observedEntries o.after
    both f = (,) <$> f fullRun <*> f shortRun
  (resF, resS) <- both $ bytesOf "the result" . results . (.outcome)
  (logF, logS) <- both $ bytesOf "a log" . logEntries . (.outcome.logs)
  let covF = coverageBytes fullRun.outcome.coverage
      covS = coverageBytes shortRun.outcome.coverage
      keysOf es = map fst es
  same "the result" resF resS (keysOf (results fullRun.outcome))
  same "the logs" logF logS [Key 0 Nothing CallLog 0]
  same "the coverage" covF covS [coverageKey]
  -- With 'TargetResult', the verdict is in. What follows describes the states,
  -- with what is known about the fork by now: nothing is fetched for it.
  judged <- liftIO getMonotonicTime
  initialKnown <- resolve (if strict then strictSeconds else 0) [vm]
  described <- liftIO $ readBaseline env
  let known = if strict then base else described
      canonical = canonicalState known
  initial <- bytesOf "the initial state" (canonical vm)
  (preStateHash, postStateHash) <- if not strict then pure (Nothing, Nothing) else do
    (preF, preS) <- both $ bytesOf "the state before the target" . canonical . (.before)
    (postF, postS) <- both $ bytesOf "the state after the target" . canonical . (.outcome.after)
    same "the state before the target" preF preS (keysOf (canonical fullRun.before ++ canonical shortRun.before))
    same "the state after the target" postF postS (keysOf (canonical fullRun.outcome.after ++ canonical shortRun.outcome.after))
    pure (Just (hashBytes preS), Just (hashBytes postS))
  let fullWait = totalWait fullRun.waits
      minimizedWait = totalWait shortRun.waits
      diff get = stateDiff env known (differences noMask (canonical (get fullRun)) (canonical (get shortRun)))
      cert = Certificate
        { criterion
        , statement = statementOf criterion fullWait minimizedWait
        , fullLength = realCalls full + 1
        , minimizedLength = realCalls shortInit + 1
        , replayedCalls = (realCalls full + 1) * length runs + realCalls shortInit + 1
        , onlyMinimal = False
        , fullWait, minimizedWait
        , fullSequenceHash = hashJSON (full ++ [target])
        , minimizedSequenceHash = hashJSON short
        , initialStateHash = if initialKnown then Just (hashBytes initial) else Nothing
        , preStateHash
        , postStateHash
        , resultHash = hashBytes resS
        , logsHash = hashBytes logS
        , coverageHash = hashBytes covS
        , coveragePoints = countPoints shortRun.outcome.coverage
        , fullGas = fullRun.outcome.gasBurned
        , minimizedGas = shortRun.outcome.gasBurned
        , preStateDiff = diff (.before)
        , postStateDiff = diff (.outcome.after)
        , queries = map (T.pack . show) (Set.toAscList seen)
        , forkBlock = env.cfg.rpcBlock <* env.cfg.rpcUrl
        }
  _ <- liftIO $ evaluate (length (show cert))
  liftIO $ do
    ended <- getMonotonicTime
    modifyIORef' times $ \(a, b) -> (a + judged - started, b + ended - judged)
  pure cert

-- | A search that takes longer ends with the shortest sequence so far. The calls
-- of a large suite can take so long that the call budget alone would keep the
-- minimizer busy with one sequence for a quarter of an hour.
searchSecondsAllowed :: Double
searchSecondsAllowed = 120

hashJSON :: ToJSON a => a -> Text
hashJSON = hashBytes . LBS.toStrict . encode

stateDiff :: Env -> Baseline -> [Difference] -> StateDiff
stateDiff env base ds = StateDiff
  { harnessSlots = length [ () | k <- keys, isStorage k, k.account == harness ]
  , otherSlots = length [ () | k <- keys, isStorage k, k.account /= harness ]
  , otherContracts = Set.size (Set.fromList [ a | k <- keys, a@(Just _) <- [k.account], a /= harness ])
  , otherFields = length [ () | k <- keys, not (isStorage k) ]
  , unsure = length (filter (unknownOnFork base) ds)
  , examples = map (ppDifference "full" "minimized") (take 5 ds)
  }
  where
  keys = map (.key) ds
  harness = Just env.cfg.solConf.contractAddr
  isStorage k = k.field == AccStorage

splitTarget :: [Tx] -> Int -> Either Text ([Tx], Tx)
splitTarget txs ix = case splitAt ix txs of
  (before, target : _)
    | ix < 0 -> Left "the target index is negative"
    | not (isReal target) -> Left "the target is not a call"
    | otherwise -> Right (before, target)
  _ -> Left "the target index is outside the sequence"

isSubsequence :: Eq a => [a] -> [a] -> Bool
isSubsequence [] _ = True
isSubsequence _ [] = False
isSubsequence xs@(x : xs') (y : ys) = if x == y then isSubsequence xs' ys else isSubsequence xs ys

pinned :: Env -> Either Text ()
pinned env
  | isJust env.cfg.rpcUrl && isNothing env.cfg.rpcBlock =
      Left "the RPC fork is not pinned: set rpcBlock, or other hosts and later runs see another state"
  | otherwise = Right ()

-- | Between any two kept calls, the shorter sequence waits for as long as the
-- calls and waits removed at that place really did ('StrictState'), or at most
-- that long ('TargetResult'), in seconds and in blocks. So it is the full
-- sequence with calls and waiting time removed, and nothing moved or added.
-- With a repeated call, any way to match the two sequences will do.
waitsRemoved :: Criterion -> [(Tx, Wait)] -> [Tx] -> Bool
waitsRemoved criterion full0 = go (Set.singleton 0)
  where
  full = V.fromList full0
  end = V.length full
  allowed waited removed = case criterion of
    StrictState -> waited == removed
    TargetResult -> fst waited <= fst removed && snd waited <= snd removed
  go starts short =
    let
      (waits, rest) = span (not . isReal) short
      waited = totalWait (map (.delay) waits)
      matches q = case rest of
        [] -> q == end
        tx : _ -> q < end && fst (full V.! q) == tx
      next = Set.fromList
        [ q + 1
        | p <- Set.toList starts
        , (q, removed) <- zip [p .. end] (scanl plus (0, 0) [ wide w | (_, w) <- V.toList (V.drop p full) ])
        , matches q, allowed waited removed ]
    in case rest of
      _ | Set.null next -> False
      [] -> True
      _ : more -> go next more

totalWait :: [Wait] -> (Integer, Integer)
totalWait = foldr (plus . wide) (0, 0)

wide :: Wait -> (Integer, Integer)
wide (t, b) = (toInteger t, toInteger b)

plus :: (Integer, Integer) -> (Integer, Integer) -> (Integer, Integer)
plus (a, b) (c, d) = (a + c, b + d)

sameRun :: Mask -> Baseline -> (Text, FreshRun) -> (Text, FreshRun) -> Either Text ()
sameRun mask base (a, x) (b, y) = either (Left . ("two replays of the full sequence disagree: " <>)) Right $ do
  compareStates mask base "state before the target" (a, x.before) (b, y.before)
  compareOutcomes mask (a, x.outcome) (b, y.outcome)
  compareStates mask base "state after the target" (a, x.outcome.after) (b, y.outcome.after)

-- | Synchronous exceptions as 'Nothing'. A killed worker still dies.
guardedMaybe :: IO a -> IO (Maybe a)
guardedMaybe act = either (const Nothing) Just <$> trySync act

trySync :: IO a -> IO (Either SomeException a)
trySync act = try act >>= \case
  Left e | Just (SomeAsyncException _) <- fromException e -> throwIO e
         | otherwise -> pure (Left e)
  Right a -> pure (Right a)

guardedText :: Text -> IO (Either Text a) -> IO (Either Text a)
guardedText what act = trySync act >>= \case
  Left e -> pure . Left $ what <> ": " <> T.take 300 (T.pack (show e))
  Right r -> pure r

-- | What the search did, for measurements.
data SearchReport = SearchReport
  { withoutUnneeded :: Int
    -- ^ calls left, with the target, after dropping those that changed nothing
  , blocking :: [(Tx, [Key])]
    -- ^ for each call kept before the target: what differs in the state before
    -- the target without it. Only for 'StrictState'.
  , replaySeconds :: Double   -- ^ the two replays of the full sequence
  , searchSeconds :: Double
  , checkSeconds :: Double    -- ^ replays and comparison of the final check
  , describeSeconds :: Double -- ^ hashing the states and listing how they differ
  } deriving (Show)

minimizeWithReport
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => Criterion -> Int -> VM Concrete -> [Tx] -> Int -> m (MinimizeOutcome, Maybe SearchReport)
minimizeWithReport = minimizeInterrupted (pure ())

-- | Runs an action between the two replays of the full sequence, so that a test
-- can change what they see; not with evm2.
minimizeInterrupted
  :: (MonadIO m, MonadThrow m, MonadReader Env m)
  => IO () -> Criterion -> Int -> VM Concrete -> [Tx] -> Int -> m (MinimizeOutcome, Maybe SearchReport)
minimizeInterrupted between criterion budget vm txs ix = do
  env <- ask
  liftIO $ either ((, Nothing) . MinimizeFailed) id <$> guardedText "a replay failed" (run env)
  where
  -- equal states can only be shown with those of hevm
  run env0 = let engine = if criterion == TargetResult then env0.evm2 else Nothing in runExceptT $ do
    (full, target) <- ExceptT . pure $ splitTarget txs ix
    ExceptT . pure $ pinned env0
    let fullReal = realCalls full + 1
    unless (budget >= 4 * fullReal) $
      throwError $ "the budget is too small: a sequence of " <> T.pack (show fullReal) <> " calls needs "
        <> T.pack (show (4 * fullReal)) <> " for the checks alone"
    started <- liftIO getMonotonicTime
    env <- liftIO $ privateEnv env0
    qs <- liftIO newQueries
    spent <- liftIO $ newIORef 0
    limit <- liftIO $ newIORef maxBound
    let
      limits = Limits { spent, limit, deadline = started + searchSecondsAllowed, engine }
      replayFull = do
        line <- replayLine env qs limits vm full
        modifyIORef' spent (+ 1)
        outcome <- runTarget env qs (V.last line.states) target
        pure (line, outcome)
    (line, outcome) <- liftIO replayFull
    -- With a fast engine the final check is the second replay, in hevm.
    again <- if isJust engine then pure Nothing else liftIO (between >> Just <$> replayFull)
    replayed <- liftIO getMonotonicTime
    when (criterion == StrictState) . void . liftIO $
      resolveBaseline env strictSeconds [V.last line.states, outcome.after]
    base <- liftIO $ readBaseline env
    let asRun l o = FreshRun { before = V.last l.states, outcome = o, waits = [] }
        repeated = maybe (Right ()) (sameRun noMask base ("first", asRun line outcome) . ("second",) . uncurry asRun) again
    case repeated of
      Left why -> pure (NotDeterministic why, Nothing)
      Right () -> do
        cheap <- liftIO $ dropUnneeded env qs limits line
        let cheapReal = realCalls (V.toList cheap.items) + 1
        -- leave room for the final check
        liftIO $ writeIORef limit (budget - fullReal - cheapReal)
        let goal = case criterion of
              StrictState -> SameState
              TargetResult -> SameOutcome $ either (const False) (const True) . compareOutcomes noMask ("", outcome) . ("",)
        found <- liftIO $ searchSmaller env qs limits guardedMaybe goal target cheap
        searched <- liftIO getMonotonicTime
        times <- liftIO $ newIORef (0, 0)
        let
          conf = env0.cfg.txConf
          report (checkSeconds, describeSeconds) = SearchReport
            { withoutUnneeded = cheapReal
            , blocking = [ (found.line.items V.! i, ks) | (i, ks) <- Map.toList found.blockers ]
            , replaySeconds = replayed - started, searchSeconds = searched - replayed, checkSeconds, describeSeconds }
          firstProven _ [] = throwError "no sequence passed the final check, not even the full one"
          firstProven n ((_, (s, complete)) : rest) =
            liftIO (checkTimed times (pure ()) (outcome <$ engine) noMask env0 criterion 1 vm txs ix s) >>= \case
              Left why | null rest -> throwError $ "the final check rejected the full sequence: " <> why
                       | otherwise -> firstProven (n + fullReal + realCalls s) rest
              Right cert -> do
                used <- liftIO $ readIORef spent
                pure $ Minimized s (cert { replayedCalls = used + n + cert.replayedCalls, onlyMinimal = complete } :: Certificate)
        candidates <- liftIO . forM [(found.line, found.complete), (cheap, False), (line, False)] $ \(l, complete) -> do
          l' <- joinWaits conf env qs limits l
          pure (realCalls (V.toList l'.items), (toSequence l' target, complete))
        proven <- firstProven 0 (sortOn fst candidates)
        spentOn <- liftIO $ readIORef times
        pure (proven, Just (report spentOn))
