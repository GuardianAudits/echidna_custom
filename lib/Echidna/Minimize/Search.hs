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
  , toSequence
  ) where

import Control.Monad (foldM)
import Data.IORef
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Vector (Vector)
import Data.Vector qualified as V

import EVM.Types (VM(..), VMType(..))

import Echidna.Minimize.Replay
import Echidna.Minimize.State
import Echidna.Transaction (hasSelfdestructed)
import Echidna.Types.Config (Env)
import Echidna.Types.Tx (Tx(..), TxCall(..), TxConf(..), catNoCalls, isUselessNoCall)

-- | What a shorter sequence has to preserve.
data Goal
  = SameState                -- ^ the state before the target
  | SameOutcome (Outcome -> Bool) -- ^ what the target does

data Limits = Limits
  { spent :: !(IORef Int) -- ^ real calls replayed so far
  , limit :: !(IORef Int) -- ^ stop searching when 'spent' reaches this
  }

-- | The calls before the target, with the state before each of them and, last,
-- the state before the target. Removed calls are kept as 'NoCall's.
data Line = Line
  { items :: !(Vector Tx)
  , states :: !(Vector (VM Concrete))
  }

isReal :: Tx -> Bool
isReal tx = tx.call /= NoCall

realCalls :: [Tx] -> Int
realCalls = length . filter isReal

realIndices :: Line -> [Int]
realIndices line = [ i | (i, tx) <- zip [0..] (V.toList line.items), isReal tx ]

-- | The sequence to share: empty delays dropped, and neighbouring ones joined
-- as long as the campaign could generate the sum itself.
toSequence :: TxConf -> Line -> Tx -> [Tx]
toSequence conf line target = join' (filter (not . isUselessNoCall) (V.toList line.items)) ++ [target]
  where
  join' (a : b : rest)
    | [ab] <- catNoCalls [a, b], fst ab.delay <= conf.maxTimeDelay, snd ab.delay <= conf.maxBlockDelay = join' (ab : rest)
    | otherwise = a : join' (b : rest)
  join' txs = txs

step :: Env -> Queries -> Limits -> VM Concrete -> Tx -> IO (VM Concrete)
step env queries limits vm tx = do
  if isReal tx then modifyIORef' limits.spent (+ 1) else pure ()
  compactVM . snd <$> execPrivate env queries vm tx

replayLine :: Env -> Queries -> Limits -> VM Concrete -> [Tx] -> IO Line
replayLine env queries limits vm txs = do
  states <- foldM (\acc tx -> (: acc) <$> step env queries limits (head' acc) tx) [compactVM vm] txs
  pure Line { items = V.fromList txs, states = V.fromList (reverse states) }
  where head' = \case { x : _ -> x; [] -> vm }

-- | The delay a call really applied. A call to a contract that destroyed
-- itself in the call before returns before the clock moves. The sender, which
-- cannot destroy itself, takes the place of the destination so that the wait
-- is not skipped in the same way.
delayOnly :: VM Concrete -> Tx -> Tx
delayOnly before tx =
  tx { call = NoCall, dst = tx.src, gas = 0, gasprice = 0, value = 0
     , delay = if hasSelfdestructed before tx.dst then (0, 0) else tx.delay }

sameState :: Baseline -> VM Concrete -> VM Concrete -> Bool
sameState base a b = null (differences noMask (canonicalState base a) (canonicalState base b))

-- | Drop every call which did nothing but pass time: reverted calls, views,
-- calls that wrote what was already there. Costs no replays, since the state
-- before and after each call is known, and execution depends on nothing else.
dropUnneeded :: Env -> Queries -> Limits -> Line -> IO Line
dropUnneeded env queries limits line = do
  base <- readBaseline env
  items <- V.iforM line.items $ \i tx ->
    if not (isReal tx) then pure tx else do
      let before = line.states V.! i
          wait = delayOnly before tx
      vm <- step env queries limits before wait
      pure $ if sameState base vm (line.states V.! (i + 1)) then wait else tx
  pure line { items }

data Trial
  = Accepted !Line !(Maybe Int)
    -- ^ and from which position on the states are the old ones again
  | Rejected [Difference]
  | OutOfBudget

-- | Replay without the given calls, from the first removed one on. Stops early
-- when the state is the known one again: what follows is then known too.
attempt :: Env -> Queries -> Limits -> Goal -> Tx -> Line -> Set Int -> IO Trial
attempt env queries limits goal target line gone = go lo (line.states V.! lo) []
  where
  n = V.length line.items
  lo = Set.findMin gone
  hi = Set.findMax gone
  itemAt p | p `Set.member` gone = delayOnly (line.states V.! p) (line.items V.! p)
           | otherwise = line.items V.! p
  accept p new = Line
    { items = V.imap (\i _ -> itemAt i) line.items
    , states = V.concat [V.take (lo + 1) line.states, V.fromList (reverse new), V.drop (p + 1) line.states] }
  go p vm new = do
    base <- readBaseline env
    broke <- (>=) <$> readIORef limits.spent <*> readIORef limits.limit
    if | p > hi && sameState base vm (line.states V.! p) -> pure $ Accepted (accept p new) (Just p)
       | p == n -> case goal of
           SameState -> pure $ Rejected (differences noMask (canonicalState base (line.states V.! p)) (canonicalState base vm))
           SameOutcome ok | broke -> pure OutOfBudget
                          | otherwise -> do
             modifyIORef' limits.spent (+ 1)
             outcome <- runTarget env queries vm target
             pure $ if ok outcome then Accepted (accept p new) Nothing else Rejected []
       | broke && isReal (itemAt p) -> pure OutOfBudget
       | otherwise -> do
           vm' <- step env queries limits vm (itemAt p)
           go (p + 1) vm' (vm' : new)

data SearchResult = SearchResult
  { line :: Line
  , complete :: Bool
    -- ^ every single remaining call was tried, and none can be removed
  , blockers :: Map Int [Key]
    -- ^ for each remaining call, how the state before the target differs
    -- without it (only for 'SameState')
  }

-- | Remove groups of calls, halving on failure, then single calls until a
-- complete pass removes none. The runner is given each trial, and turns an
-- exception into 'Nothing': without a call it needs, a later one may fail in
-- ways the campaign never sees.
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
          case Set.toList gone of
            [i] -> modifyIORef' tested (Set.insert i) >> modifyIORef' blockers (Map.insert i (map (.key) ds))
            _ -> pure ()
          pure False
        Nothing -> do
          case Set.toList gone of
            [i] -> modifyIORef' tested (Set.insert i)
            _ -> pure ()
          pure False
    whileRunning act = readIORef stop >>= \case { True -> pure (); False -> act }
    group [] = pure ()
    group is = whileRunning $ do
      ok <- try (Set.fromList is)
      if ok || length is == 1 then pure () else do
        let (early, late) = splitAt (length is `div` 2) is
        -- later calls first: fewer calls to replay
        group late
        group early
    singles = whileRunning $ do
      line <- readIORef current
      done <- readIORef tested
      case filter (`Set.notMember` done) (reverse (realIndices line)) of
        [] -> pure ()
        i : _ -> try (Set.singleton i) >> singles
  group (likely base)
  singles
  line <- readIORef current
  complete <- not <$> readIORef stop
  bs <- readIORef blockers
  pure SearchResult { line, complete, blockers = Map.restrictKeys bs (Set.fromList (realIndices line)) }
  where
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
