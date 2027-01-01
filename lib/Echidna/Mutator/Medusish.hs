{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
-- | How a medusish worker puts a sequence together: which calls come from the
-- corpus and where, and which are fresh. Translated from Medusa,
-- fuzzing/fuzzer_worker_sequence_generator.go.
module Echidna.Mutator.Medusish where

import Control.Monad.Random.Strict (MonadRandom, getRandom, getRandomR, weighted)

import Echidna.Mutator.Array (interleaveLL)
import Echidna.Mutator.Corpus (repeatOneCall, selectFromCorpus)
import Echidna.Types.Corpus (Corpus, corpusNull)
import Echidna.Types.Tx (Tx(..), TxConf(..))

-- | The place of one call in a sequence.
data Slot
  = Fresh   -- ^ a call that is made when its turn comes
  | Kept Tx -- ^ a call of the corpus
  deriving (Eq, Show)

-- | Which calls of the corpus go where. Every other place gets a fresh call.
data Strategy
  = Head       -- ^ one entry from its start, at the start
  | Tail       -- ^ the last calls of an entry, at the very end
  | Splice     -- ^ the first calls of one entry, then the last ones of another
  | Interleave -- ^ the first calls of two entries, in turns
  | Repeat     -- ^ one entry with one call repeated 2-8x in place
  deriving (Eq, Ord, Show)

-- | The strategies with their weights, fuzzing/fuzzer.go:917-924. With 'True'
-- the values of the kept calls are changed a little, each right before its call.
strategies :: [((Strategy, Bool), Rational)]
strategies =
  [ ((Head,       False), 800)
  , ((Tail,       False), 100)
  , ((Splice,     False), 200)
  , ((Interleave, False), 100)
  , ((Head,       True),   80)
  , ((Tail,       True),   10)
  , ((Splice,     True),   20)
  , ((Interleave, True),   10)
  ]

-- | A strategy, or 'Nothing' for a sequence of fresh calls only, which is
-- this share of them (fuzzer_worker_sequence_generator.go:217).
pickStrategy :: MonadRandom m => Double -> m (Maybe (Strategy, Bool))
pickStrategy freshShare = do
  draw <- getRandom
  if draw > freshShare then Just <$> weighted strategies else pure Nothing

-- | The places of a sequence of this length, and whether the values of its
-- kept calls get changed.
medusishBase :: MonadRandom m => Double -> Int -> Corpus -> m ([Slot], Bool)
medusishBase = medusishBaseWith selectFromCorpus

medusishBaseWith :: MonadRandom m => (Corpus -> m [Tx]) -> Double -> Int -> Corpus -> m ([Slot], Bool)
medusishBaseWith pick freshShare seqLen corpus = do
  picked <- if corpusNull corpus then pure Nothing else pickStrategy freshShare
  case picked of
    Nothing -> pure (replicate seqLen Fresh, False)
    Just (strategy, changed) -> (, changed) <$> arrange strategy seqLen (pick corpus)

strategiesActive :: [((Strategy, Bool), Rational)]
strategiesActive =
  [ ((Head,       False), 500)
  , ((Tail,       False),  60)
  , ((Splice,     False), 200)
  , ((Interleave, False), 140)
  , ((Repeat,     False), 100)
  , ((Head,       True),  160)
  , ((Tail,       True),   20)
  , ((Splice,     True),   70)
  , ((Interleave, True),   40)
  , ((Repeat,     True),   40)
  ]

medusishBaseActive :: MonadRandom m => (Corpus -> m [Tx]) -> Double -> Int -> Corpus -> m ([Slot], Bool)
medusishBaseActive pick freshShare seqLen corpus = do
  picked <- if corpusNull corpus then pure Nothing else do
    draw <- getRandom
    if draw > freshShare then Just <$> weighted strategiesActive else pure Nothing
  case picked of
    Nothing -> pure (replicate seqLen Fresh, False)
    Just (strategy, changed) -> (, changed) <$> arrange strategy seqLen (pick corpus)

-- | The first call of a sequence, never in the block of the deployment: at least
-- one second and one block later (fuzzing/calls/call_sequence_execution.go:90-110).
-- Only where the configuration lets no time pass, or no block, it stays there.
inNewBlock :: TxConf -> Tx -> Tx
inNewBlock conf tx
  | conf.maxTimeDelay == 0 || conf.maxBlockDelay == 0 = tx
  | otherwise = let (time, blocks) = tx.delay in tx { delay = (max 1 time, max 1 blocks) }

-- | Lay out a sequence by a strategy. The action picks an entry of the corpus,
-- which has at least one call. An entry longer than the sequence is cut.
arrange :: MonadRandom m => Strategy -> Int -> m [Tx] -> m [Slot]
arrange strategy seqLen pickEntry = case strategy of
  -- :376-388
  Head -> fillUp . take seqLen <$> pickEntry
  -- :393-406
  Tail -> do
    entry <- pickEntry
    n <- getRandomR (1, min seqLen (length entry))
    pure $ replicate (seqLen - n) Fresh ++ (Kept <$> lastCalls n entry)
  -- :412-438
  Splice -> do
    (first, second) <- (,) <$> pickEntry <*> pickEntry
    n <- getRandomR (1, min seqLen (length first))
    m <- getRandomR (0, min (seqLen - n) (length second))
    pure $ fillUp $ take n first ++ lastCalls m second
  -- :444-480
  Interleave -> do
    (first, second) <- (,) <$> pickEntry <*> pickEntry
    n <- getRandomR (1, min seqLen (length first))
    m <- getRandomR (0, min (seqLen - n) (length second))
    pure $ fillUp $ interleaveLL (take n first) (take m second)
  Repeat -> do
    entry <- pickEntry
    rep <- repeatOneCall entry
    pure $ fillUp $ take seqLen rep
  where
  fillUp calls = take seqLen $ (Kept <$> calls) ++ repeat Fresh
  lastCalls n calls = drop (length calls - n) calls
