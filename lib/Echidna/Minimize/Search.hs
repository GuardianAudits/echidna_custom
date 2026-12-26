-- | The search for a shorter sequence. Nothing here is trusted: whatever it
-- returns is checked again from scratch by "Echidna.Minimize".
module Echidna.Minimize.Search
  ( Goal(..)
  , Limits(..)
  , Line(..)
  , replayLine
  , dropUnneeded
  , searchSmaller
  , SearchResult(..)
  , realCalls
  , isReal
  , joinWaits
  , toSequence
  , Wait
  , appliedDelay
  ) where

import Control.Monad (foldM, void)
import Data.Foldable (foldl')
import Data.IORef
import Data.List (sortBy)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as V
import GHC.Clock (getMonotonicTime)

import EVM.Types (VM(..), VMType(..), W256)

import Echidna.Evm2 (Evm2)
import Echidna.Minimize.Replay
import Echidna.Minimize.State
import Echidna.Transaction (hasSelfdestructed)
import Echidna.Types.Config (Env(..), EConfig(..))
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..))

-- | What a shorter sequence has to preserve.
data Goal
  = SameState                -- ^ the state before the target
  | SameOutcome (Outcome -> Bool) -- ^ what the target does

data Limits = Limits
  { spent :: !(IORef Int) -- ^ real calls replayed so far
  , limit :: !(IORef Int) -- ^ stop searching when 'spent' reaches this
  , deadline :: !Double   -- ^ or at this time, see 'getMonotonicTime'
  , engine :: !(Maybe Evm2)
    -- ^ runs the calls before the target; the target itself always runs in hevm
  }

-- | The calls before the target, with the state before each of them and, last,
-- the state before the target. Removed calls are kept as 'NoCall's.
data Line = Line
  { items :: !(Vector Tx)
  , applied :: !(Vector Wait)
    -- ^ the delay each item really applied in the full sequence
  , states :: !(Vector (VM Concrete))
  }

-- | Seconds and blocks, as in 'Tx'
type Wait = (W256, W256)

isReal :: Tx -> Bool
isReal tx = tx.call /= NoCall

realCalls :: [Tx] -> Int
realCalls = length . filter isReal

-- | A line without anything unevaluated in its calls. Those would keep the line
-- it was made from, with all its states, and that one the line before.
evaluated :: Line -> Line
evaluated line = foldl' (flip seq) () line.items `seq` foldl' wait () line.applied `seq` line
  where wait () (t, b) = t `seq` b `seq` ()

realIndices :: Line -> [Int]
realIndices line = [ i | (i, tx) <- zip [0..] (V.toList line.items), isReal tx ]

waitIndices :: Line -> [Int]
waitIndices line = [ i | (i, tx) <- zip [0..] (V.toList line.items), not (isReal tx), tx.delay /= (0, 0) ]

-- | The delay a call really applies. A call to a contract that destroyed itself
-- in the call before returns before the clock moves.
appliedDelay :: VM Concrete -> Tx -> Wait
appliedDelay before tx = if hasSelfdestructed before tx.dst then (0, 0) else tx.delay

-- | Only the wait in place of a call. The sender, which cannot destroy itself,
-- takes the place of the destination, so that the wait is never skipped.
waitFor :: Wait -> Tx -> Tx
waitFor wait tx = tx { call = NoCall, dst = tx.src, gas = 0, gasprice = 0, value = 0, delay = wait }

exhausted :: Limits -> IO Bool
exhausted limits = do
  calls <- (>=) <$> readIORef limits.spent <*> readIORef limits.limit
  late <- (>= limits.deadline) <$> getMonotonicTime
  pure (calls || late)

step :: Env -> Queries -> Limits -> VM Concrete -> Tx -> IO (VM Concrete)
step env queries limits vm tx = do
  if isReal tx then modifyIORef' limits.spent (+ 1) else pure ()
  (_, vm') <- execFast limits.engine env queries vm tx
  pure $! compactVM vm'

replayLine :: Env -> Queries -> Limits -> VM Concrete -> [Tx] -> IO Line
replayLine env queries limits vm txs = do
  states <- foldM (\acc tx -> (: acc) <$> step env queries limits (head' acc) tx) [compactVM vm] txs
  let states' = V.fromList (reverse states)
  pure Line { items = V.fromList txs, applied = V.zipWith appliedDelay states' (V.fromList txs), states = states' }
  where head' = \case { x : _ -> x; [] -> vm }

-- | Join neighbouring waits into as few as the campaign could generate itself:
-- none is longer than its limits. The state after them stays the same.
joinWaits :: TxConf -> Env -> Queries -> Limits -> Line -> IO Line
joinWaits conf env queries limits line = do
  rows <- go (zip3 (V.toList line.items) (V.toList line.applied) (V.toList line.states))
  pure Line { items = V.fromList [ tx | (tx, _, _) <- rows ], applied = V.fromList [ w | (_, w, _) <- rows ]
            , states = V.fromList ([ vm | (_, _, vm) <- rows ] ++ [V.last line.states]) }
  where
  go [] = pure []
  go rows@(row@(tx, _, vm) : rest)
    | isReal tx = (row :) <$> go rest
    | otherwise = do
        let (waits, rest') = span (\(t, _, _) -> not (isReal t)) rows
            total = foldr (plus . (\(_, w, _) -> w)) (0, 0) waits
        (++) <$> chunks tx vm total <*> go rest'
  plus (a, b) (c, d) = (a + c, b + d)
  chunks tx vm (t, b)
    | (t, b) == (0, 0) = pure []
    | part == (0, 0) = pure [(waitFor (t, b) tx, (t, b), vm)] -- the campaign allows no waiting at all
    | otherwise = do
        vm' <- step env queries limits vm (waitFor part tx)
        ((waitFor part tx, part, vm) :) <$> chunks tx vm' (t - fst part, b - snd part)
    where part = (min t conf.maxTimeDelay, min b conf.maxBlockDelay)

-- | The sequence to share. For a line that went through 'joinWaits'.
toSequence :: Line -> Tx -> [Tx]
toSequence line target = V.toList line.items ++ [target]

sameState :: Baseline -> VM Concrete -> VM Concrete -> Bool
sameState base a b = null (differences noMask (canonicalState base a) (canonicalState base b))

-- | Drop every call which did nothing but pass time: reverted calls, views,
-- calls that wrote what was already there. Costs no replays, since the state
-- before and after each call is known, and execution depends on nothing else.
dropUnneeded :: Env -> Queries -> Limits -> Line -> IO Line
dropUnneeded env queries limits line = do
  base <- readBaseline env
  items <- V.iforM line.items $ \i tx -> do
    let wait = waitFor (line.applied V.! i) tx
    if not (isReal tx) then pure wait else do
      vm <- step env queries limits (line.states V.! i) wait
      pure $ if sameState base vm (line.states V.! (i + 1)) then wait else tx
  pure $! evaluated line { items }

data Trial
  = Accepted !Line !(Maybe Int)
    -- ^ and from which position on the states are the old ones again
  | Rejected [Difference]
  | OutOfBudget

-- | What remains of a removed item
data Removal = KeepWait | DropWait
  deriving Eq

-- | Replay without the given items, from the first removed one on. Stops early
-- when the state is the known one again: what follows is then known too.
attempt :: Env -> Queries -> Limits -> Goal -> Tx -> Line -> Map Int Removal -> IO Trial
attempt env queries limits goal target line gone = go lo (line.states V.! lo) []
  where
  n = V.length line.items
  lo = fst (Map.findMin gone)
  hi = fst (Map.findMax gone)
  waitAt p = case Map.lookup p gone of
    Just DropWait -> (0, 0)
    _ -> line.applied V.! p
  itemAt p | p `Map.member` gone = waitFor (waitAt p) (line.items V.! p)
           | otherwise = line.items V.! p
  accept p new = evaluated Line
    { items = V.imap (\i _ -> itemAt i) line.items
    , applied = V.imap (\i _ -> waitAt i) line.applied
    , states = V.concat [V.take (lo + 1) line.states, V.fromList (reverse new), V.drop (p + 1) line.states] }
  go p vm new = do
    base <- readBaseline env
    broke <- exhausted limits
    if | p > hi && sameState base vm (line.states V.! p) -> pure $! (`Accepted` Just p) $! accept p new
       | p == n -> case goal of
           SameState -> pure $ Rejected (differences noMask (canonicalState base (line.states V.! p)) (canonicalState base vm))
           SameOutcome ok | broke -> pure OutOfBudget
                          | otherwise -> do
             modifyIORef' limits.spent (+ 1)
             outcome <- runTarget limits.engine env queries vm target
             pure $! if ok outcome then Accepted (accept p new) Nothing else Rejected []
       | broke && isReal (itemAt p) -> pure OutOfBudget
       | otherwise -> do
           vm' <- step env queries limits vm (itemAt p)
           go (p + 1) vm' (vm' : new)

data SearchResult = SearchResult
  { line :: Line
  , complete :: Bool
    -- ^ every single remaining call was tried, and none can be removed. For an
    -- equal outcome: also with its wait, and also every single remaining wait.
  , blockers :: Map Int [Key]
    -- ^ for each remaining call, how the state before the target differs
    -- without it (only for 'SameState')
  }

-- | Remove groups of calls, halving on failure, then, for an equal outcome,
-- groups of waits, then single ones of both until a complete pass removes
-- none. The runner is given each trial, and turns an exception into 'Nothing':
-- without a call it needs, a later one may fail in ways the campaign never
-- sees.
searchSmaller
  :: Env -> Queries -> Limits -> (forall a. IO a -> IO (Maybe a)) -> Goal -> Tx -> Line -> IO SearchResult
searchSmaller env queries limits guarded goal target line0 = do
  base <- readBaseline env
  current <- newIORef line0
  tested <- newIORef Set.empty
  blockers <- newIORef Map.empty
  stop <- newIORef False
  let
    try gone = do
      line <- readIORef current
      trial <- guarded $ attempt env queries limits goal target line gone
      case trial of
        Just (Accepted line' known) -> do
          writeIORef current line'
          -- A trial that started where the states are unchanged would go the
          -- same way again.
          modifyIORef' tested $ \s -> maybe Set.empty (\c -> Set.filter (>= c) s) known
          pure True
        Just OutOfBudget -> writeIORef stop True >> pure False
        Just (Rejected ds) -> do
          case Map.keys gone of
            [i] -> modifyIORef' blockers (Map.insert i (map (.key) ds))
            _ -> pure ()
          pure False
        Nothing -> pure False
    running act = readIORef stop >>= \case { True -> pure False; False -> act }
    group how is = if null is then pure () else void . running $ do
      ok <- try (Map.fromList [ (i, how) | i <- is ])
      if ok || length is == 1 then pure () else do
        let (early, late) = splitAt (length is `div` 2) is
        -- later calls first: fewer calls to replay
        group how late
        group how early
      pure ok
    -- a call without its wait first: that is the most it can lose
    ways line i
      | not dropsWaits = [KeepWait]
      | isReal (line.items V.! i), line.applied V.! i /= (0, 0) = [DropWait, KeepWait]
      | otherwise = [DropWait]
    anyOf [] = pure False
    anyOf (act : acts) = running act >>= \case { True -> pure True; False -> anyOf acts }
    singles = do
      line <- readIORef current
      done <- readIORef tested
      let left = realIndices line ++ (if dropsWaits then waitIndices line else [])
      case filter (`Set.notMember` done) (sortBy (flip compare) left) of
        [] -> pure ()
        i : _ -> void . running $ do
          gone <- anyOf [ try (Map.singleton i how) | how <- ways line i ]
          stopped <- readIORef stop
          if gone || stopped then pure () else modifyIORef' tested (Set.insert i)
          singles
          pure gone
    -- Whether waits changed: they are not the ones that were tried then. Only
    -- happens after another call was removed.
    joined = do
      line <- readIORef current
      line' <- joinWaits conf env queries limits line
      writeIORef current line'
      writeIORef tested Set.empty
      let waits l = [ (l.items V.! i).delay | i <- waitIndices l ]
      pure (waits line' /= waits line)
    untilJoined = do
      singles
      stopped <- readIORef stop
      again <- if stopped then False <$ joined else joined
      if again then untilJoined else pure ()
  if dropsWaits then do
    everything <- try (Map.fromList [ (i, DropWait) | i <- realIndices line0 ++ waitIndices line0 ])
    if everything then void joined else do
      group KeepWait (likely base)
      _ <- joined
      waits <- waitIndices <$> readIORef current
      group DropWait waits
      untilJoined
  else do
    group KeepWait (likely base)
    singles
  line <- readIORef current
  complete <- not <$> readIORef stop
  bs <- readIORef blockers
  pure SearchResult { line, complete, blockers = if dropsWaits then mempty else Map.restrictKeys bs (Set.fromList (realIndices line)) }
  where
  conf = env.cfg.txConf
  dropsWaits = case goal of { SameOutcome _ -> True; SameState -> False }
  real = realIndices line0
  -- Calls worth removing in groups. For an equal outcome that is any call. For
  -- an equal state, those of whose writes nothing is left at the end.
  likely base = case goal of
    SameOutcome _ -> real
    SameState -> [ i | (i, wrote, stillWrong) <- writes, all (\k -> k `Set.notMember` stillWrong || lastWrite k > i) (Set.toList wrote) ]
      where
      canonical = canonicalState base
      at i = canonical (line0.states V.! i)
      keysOf ds = Set.fromList [ d.key | d <- ds, d.key.field `notElem` [BlockTimestamp, BlockNumber] ]
      -- position, what the call changed, and what differs from before it at the end
      writes = [ (i, keysOf (differences noMask (at i) (at (i + 1))), keysOf (differences noMask (at i) (at (V.length line0.items)))) | i <- real ]
      lastWrites = Map.fromListWith max [ (k, i) | (i, wrote, _) <- writes, k <- Set.toList wrote ]
      lastWrite k = Map.findWithDefault (-1) k lastWrites
