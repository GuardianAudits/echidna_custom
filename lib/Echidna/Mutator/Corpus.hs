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

selectAndMutate
  :: MonadRandom m
  => ([Tx] -> m [Tx])
  -> Corpus
  -> m [Tx]
selectAndMutate f corpus = do
  rtxs <- selectFromCorpus corpus
  k <- getRandomR (0, length rtxs - 1)
  f $ take k rtxs

selectAndCombine
  :: MonadRandom m
  => ([Tx] -> [Tx] -> m [Tx])
  -> (Tx -> a)
  -> Int
  -> Corpus
  -> [a]
  -> m [a]
selectAndCombine f kept ql corpus gtxs = do
  rtxs1 <- selectFromCorpus corpus
  rtxs2 <- selectFromCorpus corpus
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

-- | Put a sequence together from the corpus and generated calls. These may
-- still be actions that make a call, so the function turns a call of the
-- corpus into the same.
getCorpusMutation
  :: MonadRandom m
  => Bool
  -> CorpusMutation
  -> ((Tx -> a) -> Int -> Corpus -> [a] -> m [a])
getCorpusMutation smallSteps (RandomAppend m) = mut (mutator smallSteps m)
  where
    mut f kept ql ctxs gtxs = do
      rtxs' <- selectAndMutate f ctxs
      pure . take ql $ map kept rtxs' ++ gtxs
getCorpusMutation smallSteps (RandomPrepend m) = mut (mutator smallSteps m)
  where
    mut f kept ql ctxs gtxs = do
      rtxs' <- selectAndMutate f ctxs
      k <- getRandomR (0, ql - 1)
      pure . take ql $ take k gtxs ++ map kept rtxs'
getCorpusMutation _ RandomSplice = selectAndCombine spliceAtRandom
getCorpusMutation _ RandomInterleave = selectAndCombine interleaveAtRandom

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
