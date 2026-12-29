module Echidna.Mutator.Corpus where

import Control.Monad.Random.Strict (MonadRandom, getRandomR, weighted)
import Data.Set qualified as Set

import Echidna.Mutator.Array
import Echidna.Transaction (mutateTx, shrinkTx)
import Echidna.Types (MutationConsts)
import Echidna.Types.Corpus
import Echidna.Types.Tx (Tx)

defaultMutationConsts :: Num a => MutationConsts a
defaultMutationConsts = (1, 1, 1, 1)

fromConsts :: Num a => MutationConsts Integer -> MutationConsts a
fromConsts (a, b, c, d) = let fi = fromInteger in (fi a, fi b, fi c, fi d)

data TxsMutation = Identity
                 | Shrinking
                 | Mutation
                 | Expansion
                 | Swapping
                 | Deletion
                 | Repeat
  deriving (Eq, Ord, Show)

data CorpusMutation = RandomAppend TxsMutation
                    | RandomPrepend TxsMutation
                    | RandomSplice
                    | RandomInterleave
  deriving (Eq, Ord, Show)

-- | The flag is that of 'Echidna.ABI.mutateNum'.
mutator :: MonadRandom m => Bool -> TxsMutation -> [Tx] -> m [Tx]
mutator _ Identity  = return
mutator _ Shrinking = mapM shrinkTx
mutator smallSteps Mutation = mapM (mutateTx smallSteps)
mutator _ Expansion = expandRandList
mutator _ Swapping = swapRandList
mutator _ Deletion = deleteRandList
mutator _ Repeat = repeatOneCall

-- | Duplicate one call in place 2 to 8 times (accelerates gradual state-drift / repeated calls).
repeatOneCall :: MonadRandom m => [Tx] -> m [Tx]
repeatOneCall [] = pure []
repeatOneCall xs = do
  i <- getRandomR (0, length xs - 1)
  k <- getRandomR (2, 8 :: Int)
  case splitAt i xs of
    (pre, t : post) -> pure $ pre ++ replicate k t ++ post
    _               -> pure xs

selectAndMutate
  :: MonadRandom m
  => (Corpus -> m [Tx])
  -> ([Tx] -> m [Tx])
  -> Corpus
  -> m [Tx]
selectAndMutate pick f corpus = do
  rtxs <- pick corpus
  k <- getRandomR (0, length rtxs - 1)
  f $ take k rtxs

selectAndCombine
  :: MonadRandom m
  => (Corpus -> m [Tx])
  -> ([Tx] -> [Tx] -> m [Tx])
  -> (Tx -> a)
  -> Int
  -> Corpus
  -> [a]
  -> m [a]
selectAndCombine pick f kept ql corpus gtxs = do
  rtxs1 <- pick corpus
  rtxs2 <- pick corpus
  txs <- f rtxs1 rtxs2
  pure . take ql $ map kept txs <> gtxs

selectFromCorpus
  :: MonadRandom m
  => Corpus
  -> m [Tx]
selectFromCorpus = fmap snd . selectEntry

-- | The same with its weight, as it is in the corpus
selectEntry :: MonadRandom m => Corpus -> m (Int, [Tx])
selectEntry = weighted . map (\entry -> (entry, fromIntegral $ fst entry)) . Set.toDescList

-- | Uniform pick from the corpus (each entry has equal weight, as in Medusa).
selectEntryUniform :: MonadRandom m => Corpus -> m (Int, [Tx])
selectEntryUniform corpus = (`Set.elemAt` corpus) <$> getRandomR (0, Set.size corpus - 1)

-- | Rank-weighted pick (oldest = 1, newest = N): favors newer entries without starving early ones.
selectEntryByRank :: MonadRandom m => Corpus -> m (Int, [Tx])
selectEntryByRank = weighted . zipWith (\r entry -> (entry, r)) [1..] . Set.toAscList

-- | Hybrid pick: 85% recency-weighted (preserving frontier focus) + 15% uniform (preventing early starvation).
selectEntryHybrid :: MonadRandom m => Corpus -> m (Int, [Tx])
selectEntryHybrid corpus = do
  r <- getRandomR (0 :: Int, 19)
  if r < 3 then selectEntryUniform corpus else selectEntry corpus

-- | Put a sequence together from the corpus and generated calls. These may
-- still be actions that make a call, so the function turns a call of the
-- corpus into the same.
getCorpusMutation
  :: MonadRandom m
  => Bool
  -> CorpusMutation
  -> ((Tx -> a) -> Int -> Corpus -> [a] -> m [a])
getCorpusMutation = getCorpusMutationWith selectFromCorpus

getCorpusMutationWith
  :: MonadRandom m
  => (Corpus -> m [Tx])
  -> Bool
  -> CorpusMutation
  -> ((Tx -> a) -> Int -> Corpus -> [a] -> m [a])
getCorpusMutationWith pick smallSteps (RandomAppend m) = mut (mutator smallSteps m)
  where
    mut f kept ql ctxs gtxs = do
      rtxs' <- selectAndMutate pick f ctxs
      pure . take ql $ map kept rtxs' ++ gtxs
getCorpusMutationWith pick smallSteps (RandomPrepend m) = mut (mutator smallSteps m)
  where
    mut f kept ql ctxs gtxs = do
      rtxs' <- selectAndMutate pick f ctxs
      k <- getRandomR (0, ql - 1)
      pure . take ql $ take k gtxs ++ map kept rtxs'
getCorpusMutationWith pick _ RandomSplice = selectAndCombine pick spliceAtRandom
getCorpusMutationWith pick _ RandomInterleave = selectAndCombine pick interleaveAtRandom

seqMutatorsStateful
  :: MonadRandom m
  => MutationConsts Rational
  -> m CorpusMutation
seqMutatorsStateful (c1, c2, c3, c4) = weighted
  [(RandomAppend Identity,   800),
   (RandomPrepend Identity,  200),

   (RandomAppend Shrinking,  c1),
   (RandomAppend Mutation,   c2),
   (RandomAppend Expansion,  c3),
   (RandomAppend Swapping,   c3),
   (RandomAppend Deletion,   c3),

   (RandomPrepend Shrinking, c1),
   (RandomPrepend Mutation,  c2),
   (RandomPrepend Expansion, c3),
   (RandomPrepend Swapping,  c3),
   (RandomPrepend Deletion,  c3),

   (RandomSplice,            c4),
   (RandomInterleave,        c4)
 ]

seqMutatorsStatefulActive
  :: MonadRandom m
  => MutationConsts Rational
  -> m CorpusMutation
seqMutatorsStatefulActive (c1, c2, c3, c4) = weighted
  [(RandomAppend Identity,   720),
   (RandomPrepend Identity,  180),
   (RandomAppend Repeat,     100),

   (RandomAppend Shrinking,  c1),
   (RandomAppend Mutation,   c2),
   (RandomAppend Expansion,  c3),
   (RandomAppend Swapping,   c3),
   (RandomAppend Deletion,   c3),

   (RandomPrepend Shrinking, c1),
   (RandomPrepend Mutation,  c2),
   (RandomPrepend Expansion, c3),
   (RandomPrepend Swapping,  c3),
   (RandomPrepend Deletion,  c3),

   (RandomSplice,            c4),
   (RandomInterleave,        c4)
 ]

seqMutatorsStateless
  :: MonadRandom m
  => MutationConsts Rational
  -> m CorpusMutation
seqMutatorsStateless (c1, c2, _, _) = weighted
  [(RandomAppend Identity,   800),
   (RandomPrepend Identity,  200),

   (RandomAppend Shrinking,  c1),
   (RandomAppend Mutation,   c2),

   (RandomPrepend Shrinking, c1),
   (RandomPrepend Mutation,  c2)
  ]
