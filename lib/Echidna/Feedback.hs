{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
-- | What the campaign makes of a sequence once it has run: which kinds of workers get it, at
-- what weight, which states go into the pool, and when the pool is refreshed. What counts as
-- new, and the switches for all of this, are in "Echidna.Types.Feedback".
module Echidna.Feedback
  ( -- * After a sequence
    SequenceOutcome(..)
  , applyCrossShare
  , applyBreakAndRefresh
    -- * Sharing between kinds
  , ShareChannel(..)
  , shareTargetsFor
  , deepKinds
  , shareWith
  , computeShareWeight
    -- * States for the pool
  , leaveStart
  , leaveFrontierStart
  , leaveDiverseFrontierStart
  , leaveStartWith
    -- * Interactions
  , maxSeenInteractions
  , maxInteractionsPerFn
  , extractCallAddrs
  , stepInteraction
  ) where

import Control.DeepSeq (force)
import Control.Monad (forM_, unless, when)
import Data.IORef (atomicModifyIORef', readIORef)
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Primitive.PrimVar (atomicReadInt)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Clock (getMonotonicTimeNSec)

import EVM.ABI (AbiValue(..))
import EVM.Types (Addr, VM, VMType(Concrete))

import Echidna.Minimize.Replay (compactVM)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..), corpusFor)
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.Corpus (Corpus, clearWays, corpusNeededStates, insertCorpus, maxCorpusWeight, medianCorpusWeight)
import Echidna.Types.Feedback (EpochRefreshMode(..), FeedbackConf(..), ShareWeightMode(..))
import Echidna.Types.SavedState (Link(..), SavedState(..), StartPool, addDiverseFrontierState, addFrontierState, addState, stepRefresh)
import Echidna.Types.Signature (FunctionName)
import Echidna.Types.Stored (StoredPool)
import Echidna.Types.Tx (Tx)
import Echidna.Types.Worker (CampaignEvent(ServerLog))
import Echidna.Worker (pushCampaignEvent)

-- * After a sequence

-- | What a sequence did, as far as other workers and the pool of states are concerned. All
-- lists of calls begin after setUp.
data SequenceOutcome = SequenceOutcome
  { seqCore       :: !CoreKind
    -- ^ The kind of the worker that ran it
  , seqAllowHooks :: !Bool
    -- ^ 'Echidna.Types.Feedback.allowHooks' of this worker
  , seqReplaying  :: !Bool
    -- ^ Whether it came from the start corpus
  , seqCount      :: !Int
    -- ^ How many sequences the worker ran before it
  , seqWay        :: ![Link]
    -- ^ The way to the state of the pool where it began
  , seqBefore     :: !Int
    -- ^ How many calls led to that state. 0 when it did not begin in the pool
  , seqRealNew    :: !Bool
    -- ^ Whether it found new coverage, and not only an interaction or an extremum
  , seqInCorpus   :: ![Tx]
    -- ^ What of it was kept. This and the next three count only if something was
  , seqStartCalls :: ![Tx]
    -- ^ The calls that led to the state that it leaves for others
  , seqStartVals  :: !StoredPool
  , seqStartVm    :: !(VM Concrete)
  , seqBreakState :: !(Maybe ([Tx], StoredPool, VM Concrete))
    -- ^ Where a test failed for the first time
  }

-- | For a sequence that was kept: if it covers more than any before it, with so many
-- instructions covered now, the other deep kinds get it.
applyCrossShare :: Env -> Int -> SequenceOutcome -> IO ()
applyCrossShare env points outcome =
  when (outcome.seqRealNew && not (null targets) && not outcome.seqReplaying && outcome.seqCount > 500) $ do
    isGlobalNew <- atomicModifyIORef' env.lastSharedPoints $ \prev ->
      if points > prev then (points, True) else (prev, False)
    when isGlobalNew $ do
      leaveDiverseFrontierStart env outcome.seqCore outcome.seqWay outcome.seqStartCalls outcome.seqStartVals outcome.seqStartVm
      shareWith env False targets outcome.seqWay $ drop outcome.seqBefore outcome.seqInCorpus
  where
  targets = shareTargetsFor env.cfg.campaignConf.feedback CrossCoverage outcome.seqCore outcome.seqAllowHooks

-- | For every sequence, at its end. If a test failed for the first time, all deep kinds get that
-- state and the calls that lead there, to look for more failures around it. Then see whether the
-- pool needs a refresh.
applyBreakAndRefresh :: Env -> SequenceOutcome -> IO ()
applyBreakAndRefresh env outcome = do
  unless (null targets) $ forM_ outcome.seqBreakState $ \(calls, values, vm) -> do
    leaveFrontierStart env outcome.seqCore outcome.seqWay calls values vm
    shareWith env True targets outcome.seqWay $ drop outcome.seqBefore calls
  refreshWhenStale env outcome
  where
  targets = shareTargetsFor env.cfg.campaignConf.feedback BreakSwarm outcome.seqCore outcome.seqAllowHooks

-- | Soft stagnation epoch refresh: if 900s (15 min) pass, or epochRefreshSeqs sequences, with no
-- new test failure and <500 new instructions, refresh StartPool and slotExtrema to escape
-- converged state basins while keeping coverage bitmaps, found bugs, corpus, seenInteractions,
-- and learned dictionaries intact. What of the pool stays says 'epochRefresh'.
refreshWhenStale :: Env -> SequenceOutcome -> IO ()
refreshWhenStale env outcome = when (feedback.epochRefresh /= RefreshOff && not outcome.seqReplaying) $ forM_ env.starts $ \starts -> do
  let brokeNew = isJust outcome.seqBreakState
  -- a number of sequences has to count each one, for the clock a look now and then is enough
  when (brokeNew || isJust feedback.epochRefreshSeqs || outcome.seqCount `mod` 128 == 0) $ do
    ptsNow <- atomicReadInt env.coveragePoints
    -- at least 1: a 0 in 'staleSinceSec' means that it was never set, and the clock can start at boot
    nowSec <- max 1 . fromIntegral . (`div` 1_000_000_000) <$> getMonotonicTimeNSec
    -- evaluated only when a partial refresh begins. Whether one does is not known before the
    -- pool changes: the sequences of other workers count too
    corpora <- traverse (readIORef . corpusFor env) deepKinds
    let needed = Set.unions $ corpusNeededStates <$> corpora
    doRefresh <- atomicModifyIORef' starts $
      stepRefresh feedback.epochRefresh needed feedback.epochRefreshSeqs brokeNew nowSec ptsNow
    forM_ doRefresh $ \epochN -> do
      when (feedback.epochRefresh == RefreshLegacy) $ forM_ deepKinds $ \kind ->
        atomicModifyIORef' (corpusFor env kind) $ \corpus -> (clearWays corpus, ())
      atomicModifyIORef' env.slotExtrema $ const (Map.empty, ())
      pushCampaignEvent env $ ServerLog $ "[EpochRefresh #" <> show epochN <> "] " <> maybe "900s" (\n -> show n <> " sequences") feedback.epochRefreshSeqs
        <> " stale at " <> show ptsNow <> " instr; refreshed StartPool & extrema (corpus ways " <> waysAfter feedback.epochRefresh <> ")"
  where
  feedback = env.cfg.campaignConf.feedback
  waysAfter :: EpochRefreshMode -> String
  waysAfter = \case
    RefreshLegacy  -> "cleared"
    RefreshPartial -> "kept, with their states"
    _              -> "kept"

-- * Sharing between kinds

-- | Why a sequence goes to other kinds
data ShareChannel
  = CrossCoverage -- ^ It covers what no worker covered before
  | BreakSwarm    -- ^ A test failed after it for the first time
  deriving (Eq, Show)

-- | The kinds that get a sequence. This is the only place that decides it.
shareTargetsFor
  :: FeedbackConf
  -> ShareChannel
  -> CoreKind -- ^ of the worker that ran it
  -> Bool -- ^ 'Echidna.Types.Feedback.allowHooks' of this worker. Coverage is shared without it too
  -> [CoreKind]
shareTargetsFor feedback channel kind allowHooks = case channel of
  CrossCoverage | feedback.crossShareCoverage -> filter (/= kind) deepKinds
  BreakSwarm | allowHooks && feedback.swarmOnBreak -> deepKinds
  _ -> []

-- | The kinds that get what others found, whether the campaign has workers of them or not
deepKinds :: [CoreKind]
deepKinds = [EchidnaDeep, MedusishDeep]

-- | Put calls into the corpora of other kinds, with the way to the state where they begin.
shareWith
  :: Env
  -> Bool -- ^ Whether a test failed after them for the first time
  -> [CoreKind] -> [Link] -> [Tx] -> IO ()
shareWith env isBreakSwarm kinds way calls = unless (null calls) $ forM_ kinds $ \kind ->
  when (kind == Echidna || Map.member kind env.otherCorpora) $ do
    let !evaluated = force calls
        weightIn = computeShareWeight env.cfg.campaignConf.feedback.shareWeight isBreakSwarm
    atomicModifyIORef' (corpusFor env kind) $ \corpus -> (insertCorpus (weightIn corpus) evaluated way corpus, ())

-- | The weight of a sequence that comes into this corpus from another kind of worker, which
-- counts its sequences by itself. With 'ShareMedian' it is never more than the highest one
-- there, so many shared sequences cannot drive the weights up, whatever they are.
computeShareWeight
  :: ShareWeightMode
  -> Bool -- ^ Whether a test failed after it for the first time
  -> Corpus -> Int
computeShareWeight mode isBreakSwarm corpus = fromMaybe 1 $ do
  highest <- maxCorpusWeight corpus
  median <- medianCorpusWeight corpus
  pure $ case mode of
    ShareMaxPlusOne -> highest + 1
    ShareMedian | isBreakSwarm -> max 1 $ min highest (2 * median)
                | otherwise -> max 1 median

-- * States for the pool

-- | Let the workers of 'isDeep' kinds begin at the state that these calls led to from setUp
-- on, the first of them by this way through the pool.
leaveStart :: Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveStart = leaveStartWith addState

leaveFrontierStart :: Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveFrontierStart = leaveStartWith addFrontierState

leaveDiverseFrontierStart :: Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveDiverseFrontierStart = leaveStartWith addDiverseFrontierState

leaveStartWith
  :: (Int -> [Tx] -> SavedState -> StartPool -> StartPool)
  -> Env -> CoreKind -> [Link] -> [Tx] -> StoredPool -> VM Concrete -> IO ()
leaveStartWith addFn env kind way txs storedValues vm = forM_ env.starts $ \starts ->
  -- with the calls after it no sequence is longer than those of foundry workers
  when (length txs <= 4 * env.cfg.campaignConf.seqLen) $ do
    -- evaluated, or the pool would keep the worker and the results of the calls
    let !end = compactVM vm
        !calls = List.foldl' (\led !tx -> tx : led) [] txs
        !leftBy = Just $! kind
        !since = force $ drop (sum $ length . (.callsTo) <$> way) txs
    atomicModifyIORef' starts $ \pool ->
      (addFn env.cfg.campaignConf.startsKept since SavedState { state = end, calls, leftBy, storedValues, way, lastUse = 0 } pool, ())

-- * Interactions

maxSeenInteractions :: Int
maxSeenInteractions = 256

maxInteractionsPerFn :: Int
maxInteractionsPerFn = 16

-- | The addresses in an argument, also inside of arrays and structs
extractCallAddrs :: AbiValue -> [Addr]
extractCallAddrs = \case
  AbiAddress a        -> [a]
  AbiArray _ _ vs     -> concatMap extractCallAddrs vs
  AbiArrayDynamic _ vs -> concatMap extractCallAddrs vs
  AbiTuple vs         -> concatMap extractCallAddrs vs
  _                   -> []

-- | What of these calls of a function with active contracts as arguments was not seen yet for
-- this kind of worker, added to what was seen as far as there is room, and whether that is any.
stepInteraction
  :: CoreKind -> FunctionName -> [Addr]
  -> Set (CoreKind, FunctionName, Addr) -> (Set (CoreKind, FunctionName, Addr), Bool)
stepInteraction core name targets seen
  | forCore >= maxSeenInteractions || null picked = (seen, False)
  | otherwise = (Set.union seen (Set.fromList picked), True)
  where
  -- how many there are for this kind, and of these for this function
  (forCore, forFn) = Set.foldl' count (0, 0) seen
  count :: (Int, Int) -> (CoreKind, FunctionName, Addr) -> (Int, Int)
  count (!ofCore, !ofFn) (k, n, _)
    | k /= core = (ofCore, ofFn)
    | n == name = (ofCore + 1, ofFn + 1)
    | otherwise = (ofCore + 1, ofFn)
  fresh = [ (core, name, a) | a <- List.nub targets, (core, name, a) `Set.notMember` seen ]
  picked = take (max 0 $ min (maxSeenInteractions - forCore) (maxInteractionsPerFn - forFn)) fresh
