{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
{-# LANGUAGE GADTs #-}

-- | How a foundry worker gets its runs done. Most calls find nothing: no new
-- coverage and no failure. To hand each of them to Haskell and back takes longer
-- than a cheap call runs. So the core plays whole runs in Rust, for a tenth of a
-- second at a time ("Echidna.FoundryBatch"), and Haskell gets sums. A run with
-- anything to look at leaves no trace there. It comes back as a list of calls and
-- is played again like any other sequence, so tests, coverage, corpus and breaks
-- are judged in one place only. docs/cores.md, @foundryRuns@, says it for users.
module Echidna.FoundryRuns
  ( foundryTurn
  , foundryRun
  , noteNumbers
  ) where

import Control.Concurrent.STM (atomically, modifyTVar')
import Control.Monad (forM_, void, unless, when)
import Control.Monad.Catch (MonadThrow)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Random.Strict (MonadRandom)
import Control.Monad.Reader (MonadReader, ask)
import Control.Monad.State.Strict (MonadState, get, gets, modify')
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (find, nub, (!?))
import Data.Maybe (fromMaybe, isJust)
import Data.Text qualified as T
import Data.Word (Word64)
import GHC.Clock (getMonotonicTime)

import EVM.Types hiding (Env)

import Echidna.Cluster.Hooks (countRuns)
import Echidna.Evm2 (noteMany, noteRefused)
import Echidna.Execution (CoreRun(..), callseqWith, turnOfHevm)
import Echidna.Foundry
import Echidna.FoundryBatch
import Echidna.FoundryCompare (comparing)
import Echidna.LogicalCoverage (FunctionSum(..), addFunctionSums, updateLogicalCoverage)
import Echidna.LogicalCoverage.Types (CallStats(..))
import Echidna.Signs (canSee, signsOf)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..))
import Echidna.Types.Cluster (BreakCollector(..), SequenceOrigin(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (FoundryRuns(..))
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (Evm2, Worker(..))
import Echidna.Types.Tx (Tx(..), TxConf(..), basicTx)
import Echidna.Unconfirmed (Dispute(..), keepFirst, runInHevm)

-- | What a worker can do: read its state and the settings, throw dice, run calls.
type Fuzzing m = (MonadIO m, MonadThrow m, MonadRandom m, MonadReader Env m, MonadState WorkerState m)

-- | Give the core its turn: many runs in Rust, or one here. 'False', and no call,
-- when the core failed before.
foundryTurn :: Fuzzing m => m () -> VM Concrete -> FoundryCore -> Int -> m Bool
foundryTurn callback vm core testLimit = do
  env <- ask
  worker <- get
  quick <- liftIO $ playsInRust env core worker
  open <- liftIO $ readIORef core.runIsOpen
  begun <- liftIO getMonotonicTime
  goesOn <- case env.evm2 of
    Just evm2 | quick || open -> batch callback vm core evm2 =<< limits env worker quick
    _ -> foundryRun callback vm Generated core []
  ended <- liftIO getMonotonicTime
  worker' <- get
  let spent = Cost { seconds = ended - begun, calls = fromIntegral $ worker'.ncalls - worker.ncalls }
  -- the end of a run that began in Rust says nothing about either way
  goesOn <$ unless (open && not quick) (liftIO $ modifyIORef' core.pace $ paceAfter quick spent)
  where
  limits env worker quick = pure Limits
    { milliseconds = if quick then Just $ fromMaybe 100 env.cfg.campaignConf.foundryBatch else Nothing
    , atMost = Just $ if quick then testLimit - worker.ncalls else 0
    , untilHevm = nextTurn env.cfg.campaignConf worker
    , everyRun = env.cfg.campaignConf.foundryRuns == BothWays
    }
  -- counted from the runs that this worker made
  nextTurn conf worker
    | conf.engineCheck <= 0 = Nothing
    | otherwise = find (turnOfHevm conf worker.workerId . (worker.ncallseqs +)) [1 .. conf.engineCheck]

-- | One run. The core chooses each call right before it runs here. 'False', and no
-- call, when the core failed before.
foundryRun
  :: Fuzzing m
  => m () -> VM Concrete
  -> SequenceOrigin -- ^ of a run that replays a start file. Between those it makes runs of its own
  -> FoundryCore
  -> [FilePath] -- ^ the start files, if it can be the replay of one
  -> m Bool
foundryRun callback vm origin core files = liftIO (beginRun core) >>= \case
  Nothing -> pure False
  Just start -> do
    modify' $ \worker -> worker { startFile = (files !?) =<< start.file }
    void $ callseqWith (Just $ CoreRun start.from (atEnd core) (afterCall core) (timeLeft core)) (maybe Generated (const origin) start.file) callback vm $ repeat $ liftIO $ nextCall core
    liftIO $ endRun core
    modify' $ \worker -> worker { startFile = Nothing }
    True <$ noteNumbers core

-- | Let the status and the reports see how the core is doing.
noteNumbers :: (MonadIO m, MonadState WorkerState m) => FoundryCore -> m ()
noteNumbers core = do
  numbers <- liftIO $ numbersOf core
  modify' $ \worker -> worker { coreNumbers = numbers }

-- * Runs in Rust

-- | Whether the next runs may be played there. Rust can judge neither every kind of
-- test nor every setting. The first run is made here, because it also looks at the
-- state after setUp.
playsInRust :: Env -> FoundryCore -> WorkerState -> IO Bool
playsInRust env core worker = do
  tests <- traverse readIORef env.testRefs
  pace <- readIORef core.pace
  pure $ conf.foundryRuns /= StepByStep && conf.engine == FastEvm && conf.coverageEnabled
    && not env.cfg.allEvents && all canSee tests
    && null worker.sampledFunctions && worker.ncallseqs > 0
    && (cheaperInRust pace || conf.foundryRuns == BothWays || isJust conf.foundryBatch)
  where conf = env.cfg.campaignConf

-- | Let Rust play until a limit, count what it did, and look at the run that comes
-- back, if there is one.
batch :: Fuzzing m => m () -> VM Concrete -> FoundryCore -> Evm2 -> Limits -> m Bool
batch callback vm core evm2 limits = do
  env <- ask
  answer <- liftIO $ do
    -- the states that were kept here would stay for ever, see 'playAhead'
    writeIORef core.saved mempty
    signs <- signsOf env core.targets
    playBatch env evm2 core signs limits
  liftIO $ writeIORef core.runIsOpen $ case answer of
    Just Batch { end = Pause open } -> open
    Just Batch { end = Missing _ } -> True
    _ -> False
  case answer of
    Nothing -> pure False
    Just Batch { sums, end } -> do
      count vm core evm2 sums
      case end of
        Pause _ -> pure ()
        Missing learn -> liftIO learn
        ComesBack run -> do
          forM_ (nub $ map fst run.why) $ \why -> liftIO $
            noteMany evm2 ("evm2: runs of foundry workers played again, " <> inWords why) 1
          comparing evm2 core vm run $ do
            played@(_, new) <- playAgain callback vm core evm2 run []
            -- no wrong result, but played twice for nothing: another worker was there before,
            -- or a contract was deployed again with other immutables
            when (not new && any ((== SomethingNew) . fst) run.why) $ liftIO $ void $
              noteMany evm2 "evm2: runs of foundry workers with something new for Rust and nothing new here" 1
            pure played
        Refused why run -> do
          liftIO $ noteRefused evm2 $ T.unpack why
          void $ playAgain callback vm core evm2 run $ goOn run
          liftIO $ endRun core
      True <$ noteNumbers core
  where
  inWords = \case
    SomethingNew -> "with something new"
    Sign -> "a test may have failed"
    Question -> "an invariant may have failed"
    TurnOfHevm -> "for hevm to check"
    EveryRun -> "to compare"
    Forgotten -> "Rust had forgotten coverage"
  -- the call that the core waits for, then those that it chooses after it
  goOn run = [ liftIO $ Just tx <$ writeIORef core.worker.asked (Just (core.core, calldata)) | Just (tx, calldata) <- [run.waiting] ]
    <> repeat (liftIO $ nextCall core)

-- | Which way the next turn goes: the one that costs less for each call, and now and
-- then the other one, because what a worker finds changes.
cheaperInRust :: Pace -> Bool
cheaperInRust pace = if pace.left == 0 then not better else better
  where better = perCall pace.inRust <= perCall pace.here

-- | A turn is over. A way that was tried and is still the dearer one has to wait twice
-- as long for its next try.
paceAfter :: Bool -> Cost -> Pace -> Pace
paceAfter wasInRust spent pace = case (pace.left, cheaper after == wasInRust) of
  (0, False) -> after { left = doubled, patience = doubled }
  (0, True)  -> after { left = shortest, patience = shortest }
  _          -> after { left = pace.left - 1 }
  where
  after = if wasInRust then pace { inRust = add pace.inRust } else pace { here = add pace.here }
  cheaper p = perCall p.inRust <= perCall p.here
  doubled = min 320 $ 2 * pace.patience
  add old = Cost { seconds = 0.8 * old.seconds + spent.seconds, calls = 0.8 * old.calls + spent.calls }

-- | 0 when nothing is known, so that both ways are tried in the beginning.
perCall :: Cost -> Double
perCall cost = if cost.calls <= 0 then 0 else cost.seconds / cost.calls

-- | Add what the runs did that stayed in Rust.
count :: Fuzzing m => VM Concrete -> FoundryCore -> Evm2 -> Sums -> m ()
count vm core evm2 sums = when (sums.runs > 0) $ do
  env <- ask
  let conf = env.cfg.campaignConf
      calls = [ (dst, function.signature, function.stats.totalCalls) | function@FunctionSum { target = dst } <- sums.functions ]
      other (dst, calldata, how) = (tx { call = decodeCall core.functions dst calldata }, resultOf how)
        where tx = basicTx "" [] 0 dst env.cfg.txConf.txGas (0, 0)
      others = other <$> sums.others
  void $ liftIO $ noteMany evm2 "evm2: runs of foundry workers that stayed in Rust" sums.runs
  when conf.logicalCoverage $ do
    known <- gets (.logicalCoverage)
    logicalCoverage <- addFunctionSums conf.logicalCoverageMaxReasons vm sums.functions known
      >>= updateLogicalCoverage conf.logicalCoverageMaxReasons vm others
    modify' $ \worker -> (worker :: WorkerState) { logicalCoverage }
  liftIO $ atomically $ do
    forM_ env.breakCollector $ \collector -> modifyTVar' collector.executed (+ sums.calls)
    forM_ env.cluster $ \cluster -> countRuns cluster calls (fst <$> others)
  modify' $ \worker -> worker
    { ncalls = worker.ncalls + sums.calls + sums.runs -- as 'evalSeq' counts
    , ncallseqs = worker.ncallseqs + sums.runs
    , totalGas = worker.totalGas + sums.gas
    }

resultOf :: HowEnded -> VMResult Concrete
resultOf how = if how.reverted then VMFailure (Revert output) else VMSuccess output
  where output = ConcreteBuf how.output

-- * A run that comes back

-- | Play it like any other sequence. The core knows its calls already. More calls can
-- follow, and those it hears of.
playAgain :: Fuzzing m => m () -> VM Concrete -> FoundryCore -> Evm2 -> GivenBack -> [m (Maybe Tx)] -> m (VM Concrete, Bool)
playAgain callback vm core evm2 run more = do
  env <- ask
  from <- liftIO $ if null run.before then pure Nothing else Just <$> core.playAhead run.before
  liftIO $ writeIORef core.sofar (foldMap (.calls) from, (0, 0))
  liftIO $ clockForAgain core
  expected <- liftIO $ newIORef $ snd <$> run.made
  burned <- liftIO $ newIORef $ maybe vm.burned (.state.burned) from
  parted <- liftIO $ newIORef []
  let look tx result = do
        afterCall core tx result
        compareEnd expected burned parted tx result
  end <- callseqWith (Just $ CoreRun from (atEnd core) look (timeLeft core)) Generated callback vm $ (pure . Just . fst <$> run.made) <> more
  differences <- liftIO $ readIORef parted
  when (not $ null differences) $ liftIO $ do
    let txs = foldMap (reverse . (.calls)) from <> map fst run.made
        cause = "a run of a foundry worker ends differently when it is played again"
    hevm <- runInHevm env vm txs
    keepFirst env evm2 Dispute { cause, says = differences, vm0 = vm, txs, hevm, fast = Nothing }
  pure end

-- | See if a call ended as it did in Rust. Only the first difference is of interest.
compareEnd :: IORef [HowEnded] -> IORef Word64 -> IORef [String] -> Tx -> (VMResult Concrete, VM Concrete) -> IO ()
compareEnd expected burned parted tx (result, vm) = do
  gasBefore <- atomicModifyIORef' burned (vm.burned,)
  atomicModifyIORef' expected (\case { [] -> ([], Nothing); first : rest -> (rest, Just first) }) >>= mapM_ (\inRust -> do
    earlier <- readIORef parted
    let now = howEnded (vm.burned - gasBefore) result
    when (null earlier && now /= inRust) $
      writeIORef parted ["in Rust: " <> show inRust, "again: " <> show now, "the call: " <> show tx])

howEnded :: Word64 -> VMResult Concrete -> HowEnded
howEnded gasUsed = \case
  VMSuccess (ConcreteBuf output) -> HowEnded { reverted = False, gasUsed, output }
  VMFailure (Revert (ConcreteBuf output)) -> HowEnded { reverted = True, gasUsed, output }
  _ -> HowEnded { reverted = True, gasUsed, output = "" }
