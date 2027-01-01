module Echidna.Types.SavedState where

import Control.DeepSeq (force)
import Data.List (minimumBy, tails)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing, listToMaybe)
import Data.Ord (comparing)
import Data.Set (Set)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Types.Core (CoreKind)
import Echidna.Types.Feedback (EpochRefreshMode(..))
import Echidna.Types.Stored (StoredPool, emptyStoredPool)
import Echidna.Types.Tx (Tx)

-- | A state that a sequence left, for later ones to begin at. It shares with the
-- state after setUp, and with the others, whatever did not change.
data SavedState = SavedState
  { state :: VM Concrete
  , calls :: [Tx]
    -- ^ The calls that lead there from the state after setUp, the last one first.
    -- States of the same sequence share them.
  , leftBy :: Maybe CoreKind
    -- ^ In the pool of all workers the kind of the one that left it. Nothing for a state
    -- that a foundry core keeps for itself
  , storedValues :: !StoredPool
    -- ^ In the pool: values that the calls wrote to the storage, see 'WorkerState'
  , way :: ![Link]
    -- ^ In the pool: the states that lead there from setUp, this one first
  , lastUse :: !Int
    -- ^ In the pool: when it came in or a sequence began there, by the 'clock'
  }

-- | A state on the way to another one. It can have left the pool.
data Link = Link
  { number  :: !Int -- ^ of the state in the pool
  , callsTo :: ![Tx] -- ^ from the state before it on the way, or from setUp
  } deriving (Eq, Show)

-- | A state that no pool has
ofNoPool :: VM Concrete -> [Tx] -> SavedState
ofNoPool state calls = SavedState { state, calls, leftBy = Nothing, storedValues = emptyStoredPool, way = [], lastUse = 0 }

-- | The pool at whose states the workers of 'isDeep' kinds begin
data StartPool = StartPool
  { states :: !(Map Int SavedState)
    -- ^ By their numbers. All that are alive, those on the way to others too
  , clock :: !Int
    -- ^ One further with every state that comes in, every sequence that begins at one and
    -- every refresh. States get their numbers from it, so it never goes back, see 'refreshPool'
  , frontier :: ![Int]
    -- ^ Break lane: up to 4 most recent first-failure state IDs
  , diverseFrontier :: ![Int]
    -- ^ Diverse lane: up to 4 recent extremum / global-new-code state IDs, deduplicated by root ancestor
  , staleSinceSec :: !Int
    -- ^ When progress was last reset, in seconds of the monotonic clock: by a new test failure,
    -- enough new instructions since 'milestonePts', or a refresh. 0 before the first one, so
    -- times given here are from 1 on
  , milestonePts :: !Int
    -- ^ Global instruction count at last progress reset
  , epochCount :: !Int
    -- ^ Number of stagnation basin refreshes performed
  , staleSeqCount :: !Int
    -- ^ With @epochRefreshSeqs@: how many sequences of all workers ended since progress was
    -- last reset
  }

emptyPool :: StartPool
emptyPool = StartPool
  { states = Map.empty
  , clock = 0
  , frontier = []
  , diverseFrontier = []
  , staleSinceSec = 0
  , milestonePts = 0
  , epochCount = 0
  , staleSeqCount = 0
  }

-- | After a sequence, with the second of the monotonic clock (from 1 on) and the number of
-- instructions covered: note progress, or begin a new epoch if there was none for too long,
-- and say which one it is. Too long is 900 seconds, or so many sequences if a number is given.
-- Only with the number every sequence has to come here.
--
-- The set has the numbers of the states that 'RefreshPartial' keeps. Nothing else looks at it,
-- so it costs nothing as long as no such refresh begins.
stepRefresh :: EpochRefreshMode -> Set Int -> Maybe Int -> Bool -> Int -> Int -> StartPool -> (StartPool, Maybe Int)
stepRefresh mode needed afterSeqs brokeNew nowSec ptsNow pool
  | mode == RefreshOff = (pool, Nothing)
  | pool.staleSinceSec == 0 || brokeNew || ptsNow >= pool.milestonePts + 500 =
      (pool { staleSinceSec = nowSec, milestonePts = max pool.milestonePts ptsNow, staleSeqCount = 0 }, Nothing)
  | maybe (nowSec - pool.staleSinceSec >= 900) (ended >=) afterSeqs =
      (refreshPoolBy mode needed nowSec ptsNow pool, Just (pool.epochCount + 1))
  | isJust afterSeqs = (pool { staleSeqCount = ended }, Nothing)
  | otherwise = (pool, Nothing)
  where
  ended = pool.staleSeqCount + 1

refreshPoolBy :: EpochRefreshMode -> Set Int -> Int -> Int -> StartPool -> StartPool
refreshPoolBy mode needed = case mode of
  -- the caller also clears the ways in the corpora
  RefreshLegacy   -> refreshPool
  RefreshKeepWays -> refreshPoolKeepingBeginnings
  -- what it does more is in 'Echidna.Agent.Fuzzer.chooseStart'
  RefreshRevive   -> refreshPoolKeepingBeginnings
  RefreshPartial  -> refreshPoolPartial needed
  RefreshOff      -> \_ _ -> id

-- | Begin a new epoch at this second of the monotonic clock (from 1 on), with so many
-- instructions covered: all states leave the pool.
--
-- This is the half of 'RefreshLegacy' that concerns the pool. The other one is
-- 'Echidna.Types.Corpus.clearWays' on the corpora of the deep kinds: the sequences stay there, but
-- without the ways to where they began, so they count as begun after setUp. Most of them do not
-- reach again from setUp what they found (finding A3 of the hardening review). This stays until an
-- A/B run has measured 'refreshPoolKeepingBeginnings' against it.
--
-- The 'clock' goes on and must never start again. Links outlive their states: a worker that
-- runs a sequence during the refresh still holds the 'way' to where it began, and leaves new
-- states with it afterwards. If numbers were given twice, 'nearest' would find an unrelated new
-- state under the number of an old one, and the calls after it would run from the wrong state.
-- With new numbers only, an old link finds nothing, and all calls from setUp on are made.
refreshPool :: Int -> Int -> StartPool -> StartPool
refreshPool = refreshPoolKeepingBeginnings

-- | The same change of the pool as 'refreshPool', for a caller that leaves the corpora alone, so
-- the ways to where their sequences began stay. Their states are gone, so 'nearest' gives all
-- calls from setUp on for them. These ways can be too long for a sequence, which changes what the
-- workers run ('PassedOver', or 'reviveWithin').
refreshPoolKeepingBeginnings :: Int -> Int -> StartPool -> StartPool
refreshPoolKeepingBeginnings nowSec ptsNow pool = pool
  { states = Map.empty
  , clock = pool.clock + 1
  , frontier = []
  , diverseFrontier = []
  , staleSinceSec = nowSec
  , milestonePts = ptsNow
  , epochCount = pool.epochCount + 1
  , staleSeqCount = 0
  }

-- | The same, but the states with these numbers stay too: those on the ways to where the sequences
-- of the corpora began, see 'Echidna.Types.Corpus.corpusNeededStates'.
refreshPoolPartial :: Set Int -> Int -> Int -> StartPool -> StartPool
refreshPoolPartial needed nowSec ptsNow pool = (refreshPoolKeepingBeginnings nowSec ptsNow pool)
  { states = Map.restrictKeys pool.states needed }

data FrontierLane = NoFrontier | BreakLane | DiverseLane
  deriving (Eq, Show)

-- | Add a state to at most so many, with the calls made since the last one on its 'way'.
-- The one that nobody has begun at for the longest time leaves (preferring non-frontier states).
addState :: Int -> [Tx] -> SavedState -> StartPool -> StartPool
addState = addStateWith NoFrontier

-- | Pin into the break-lane frontier (first test failures).
addFrontierState :: Int -> [Tx] -> SavedState -> StartPool -> StartPool
addFrontierState = addStateWith BreakLane

-- | Pin into the diverse-lane frontier (storage extrema & post-warmup new code, deduplicated by root ancestor).
addDiverseFrontierState :: Int -> [Tx] -> SavedState -> StartPool -> StartPool
addDiverseFrontierState = addStateWith DiverseLane

rootOfWay :: [Link] -> Int
rootOfWay [] = 0
rootOfWay xs = (last xs).number

addStateWith :: FrontierLane -> Int -> [Tx] -> SavedState -> StartPool -> StartPool
addStateWith lane most since saved pool =
  let !f = force $ filter (`Map.member` states') frontier'
      !df = force $ filter (`Map.member` states') diverse'
  in pool
    { states = states'
    , clock = now
    , frontier = f
    , diverseFrontier = df
    }
  where
  now = pool.clock + 1
  way' = Link now since : saved.way
  states = Map.insert now saved { way = way', lastUse = now } pool.states
  frontier' = case lane of
    BreakLane -> take 4 (now : filter (/= now) pool.frontier)
    _         -> pool.frontier
  newRoot = rootOfWay way'
  sameRoot k = case Map.lookup k states of
    Just s  -> rootOfWay s.way == newRoot
    Nothing -> False
  diverse' = case lane of
    DiverseLane -> take 4 (now : filter (\k -> k /= now && not (sameRoot k)) pool.diverseFrontier)
    _           -> pool.diverseFrontier
  states' = withoutUnused most (frontier' ++ diverse') states

-- | If these are more than so many, these without the one that nobody has begun at for the longest
-- time. Those with the given numbers stay while there are others.
withoutUnused :: Int -> [Int] -> Map Int SavedState -> Map Int SavedState
withoutUnused most pinned states = if Map.size states > most then Map.delete unused states else states
  where
  evictable = [ entry | entry@(k, _) <- Map.toList states, k `notElem` pinned ]
  candidates = if null evictable then Map.toList states else evictable
  unused = fst $ minimumBy (comparing $ (.lastUse) . snd) candidates

-- | A sequence begins at this state.
useState :: SavedState -> StartPool -> StartPool
useState saved pool = pool { states = foldr (Map.adjust used . (.number)) pool.states $ take 1 saved.way, clock = now }
  where
  now = pool.clock + 1
  used it = it { lastUse = now }

-- | The last state on this way that is still there, or Nothing for that after setUp, and
-- the calls that lead from it to the end of the way.
nearest :: StartPool -> [Link] -> (Maybe SavedState, [Tx])
nearest pool = go []
  where
  go between = \case
    [] -> (Nothing, between)
    link : before -> case Map.lookup link.number pool.states of
      Just saved -> (Just saved, between)
      Nothing -> go (link.callsTo <> between) before

-- | How a state that left the pool is made again
data Revival = Revival
  { reviveFrom :: !(Maybe SavedState)
    -- ^ The sequence begins there, or after setUp
  , reviveBy :: ![Tx]
    -- ^ and has just these calls
  , revived :: !Int
    -- ^ The number of the state where they lead
  , wayBefore :: ![Link]
    -- ^ The states that lead there from setUp, the last one first, without itself
  }

-- | On this way, the last state after the nearest one that is still there which at most so many
-- calls reach again. Nothing: not even the first one.
reviveWithin :: Int -> StartPool -> [Link] -> Maybe Revival
reviveWithin room pool way = listToMaybe
  [ Revival { reviveFrom, reviveBy, revived = link.number, wayBefore }
  | link : wayBefore <- takeWhile isGone $ tails way
  , let (reviveFrom, reviveBy) = nearest pool (link : wayBefore)
  , not (null reviveBy), length reviveBy <= room
  ]
  where
  isGone = \case
    link : _ -> isNothing $ Map.lookup link.number pool.states
    [] -> False

-- | 'addState' for a state that was in the pool before, under its old number. Else the ways
-- that lead there would not find it. Nothing else gets the number: the same calls from the
-- same state lead to the same one.
reviveState :: Int -> Int -> [Tx] -> SavedState -> StartPool -> StartPool
reviveState number most since saved pool
  -- another worker was faster
  | number `Map.member` pool.states = pool
  | otherwise =
      let states = withoutUnused most (pool.frontier ++ pool.diverseFrontier) $
            Map.insert number saved { way = Link number since : saved.way, lastUse = now } pool.states
          !frontier = force $ filter (`Map.member` states) pool.frontier
          !diverseFrontier = force $ filter (`Map.member` states) pool.diverseFrontier
      in pool { states, clock = now, frontier, diverseFrontier }
  where
  now = pool.clock + 1

-- | Where a sequence of a worker of a deep kind begins, for the count in the report
data Beginning
  = OwnState     -- ^ where the sequence of the corpus began that it takes calls from
  | BeforeIt     -- ^ at a state before that one, which is gone, with the calls in between
  | Revived      -- ^ the same, but only to make a state again that had left the pool
  | OnTheWay     -- ^ without the corpus: at a state on the way to one of the pool, or there
  | AfterSetUp   -- ^ after setUp, with the corpus or without it
  | PassedOver   -- ^ besides one of these: too many calls to where the first choice began
  deriving (Eq, Ord, Show)
