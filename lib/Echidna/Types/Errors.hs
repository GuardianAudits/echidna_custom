-- | The count of errors that nobody expected, see "Echidna.Errors".
module Echidna.Types.Errors where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq, ViewL(..), (|>))
import Data.Sequence qualified as Seq
import Data.Word (Word64)

data ErrorState = ErrorState
  { byClass :: !(Map String Int)
    -- ^ How many there were of each class
  , total :: !Int
    -- ^ The sum of these
  , recent :: !(Seq Word64)
    -- ^ When the last ones came, the newest at the end, in nanoseconds of a clock that only goes
    -- up. No more than the limit, so a campaign of many days does not fill the memory
  } deriving (Eq, Show)

noErrors :: ErrorState
noErrors = ErrorState { byClass = Map.empty, total = 0, recent = Seq.empty }

-- | One more error of this class at this time. The first argument is the limit.
addError :: Int -> Word64 -> String -> ErrorState -> ErrorState
addError limit !now cls before = ErrorState
  { byClass = Map.insertWith (+) cls 1 before.byClass
  , total = before.total + 1
  , recent = Seq.drop (Seq.length times - max 0 limit) times
  }
  where times = before.recent |> now

-- | Whether so many errors came within so many seconds until now. Never with a limit below 1.
isBurst :: Int -> Int -> Word64 -> ErrorState -> Bool
isBurst limit window now errors = limit > 0 && Seq.length errors.recent >= limit && case Seq.viewl errors.recent of
  -- without a difference: with several threads the times can be a little out of order
  oldest :< _ -> now < oldest + fromIntegral (max 0 window) * 1_000_000_000
  EmptyL -> False
