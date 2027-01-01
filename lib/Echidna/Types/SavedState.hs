module Echidna.Types.SavedState where

import Control.DeepSeq (force)
import Data.List (minimumBy)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)

import EVM.Types (VM, VMType(Concrete))

import Echidna.Types.Core (CoreKind)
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
  , beginnings :: !(Map (CoreKind, (Int, [Tx])) [Link])
    -- ^ The way to where the sequences of the corpora of these kinds began, which have only
    -- the calls after that. Those that are missing here began after setUp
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
  }

emptyPool :: StartPool
emptyPool = StartPool Map.empty Map.empty 0 [] [] 0 0 0

-- | Begin a new epoch at this second of the monotonic clock (from 1 on), with so many
-- instructions covered: all states leave the pool, and sequences of the corpora count as begun
-- after setUp.
--
-- The sequences themselves stay in the corpora, but without the ways to where they began. Most
-- of them do not reach again from setUp what they found (finding A3 of the hardening review). This
-- stays until an A/B run has measured 'refreshPoolKeepingBeginnings' against it.
--
-- The 'clock' goes on and must never start again. Links outlive their states: a worker that
-- runs a sequence during the refresh still holds the 'way' to where it began, and leaves new
-- states with it afterwards. If numbers were given twice, 'nearest' would find an unrelated new
-- state under the number of an old one, and the calls after it would run from the wrong state.
-- With new numbers only, an old link finds nothing, and all calls from setUp on are made.
refreshPool :: Int -> Int -> StartPool -> StartPool
refreshPool nowSec ptsNow pool = (refreshPoolKeepingBeginnings nowSec ptsNow pool) { beginnings = Map.empty }

-- | 'refreshPool', but the ways to where the sequences of the corpora began stay. Their states
-- are gone, so 'nearest' gives all calls from setUp on for them. No campaign uses it yet: these
-- ways can be too long for a sequence, which changes what the workers run ('PassedOver').
refreshPoolKeepingBeginnings :: Int -> Int -> StartPool -> StartPool
refreshPoolKeepingBeginnings nowSec ptsNow pool = pool
  { states = Map.empty
  , clock = pool.clock + 1
  , frontier = []
  , diverseFrontier = []
  , staleSinceSec = nowSec
  , milestonePts = ptsNow
  , epochCount = pool.epochCount + 1
  }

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
  pinned = frontier' ++ diverse'
  evictable = [ entry | entry@(k, _) <- Map.toList states, k `notElem` pinned ]
  candidates = if null evictable then Map.toList states else evictable
  unused = fst $ minimumBy (comparing $ (.lastUse) . snd) candidates
  states' = if Map.size states > most then Map.delete unused states else states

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

-- | Where a sequence of a worker of a deep kind begins, for the count in the report
data Beginning
  = OwnState     -- ^ where the sequence of the corpus began that it takes calls from
  | BeforeIt     -- ^ at a state before that one, which is gone, with the calls in between
  | OnTheWay     -- ^ without the corpus: at a state on the way to one of the pool, or there
  | AfterSetUp   -- ^ after setUp, with the corpus or without it
  | PassedOver   -- ^ besides one of these: too many calls to where the first choice began
  deriving (Eq, Ord, Show)
