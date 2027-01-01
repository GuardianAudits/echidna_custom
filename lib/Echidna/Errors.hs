-- | Errors that nobody expected and after which Echidna goes on. They are counted by their
-- class, the log has the first of each, and when there are too many the campaign ends and does
-- not go on as if nothing were wrong.
module Echidna.Errors
  ( maxUnexpectedErrors
  , classifyException
  , noteUnexpectedError
  , recordUnexpectedError
  , errorSummary
  , ppUnexpectedErrors
  ) where

import Control.Exception (Exception(..), SomeAsyncException, SomeException(..), throwIO)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (intercalate, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Ord (Down(..))
import Data.Typeable (typeOf)

import Echidna.Evm2 (Evm2Error)
import Echidna.Onchain (hideRpcOf)
import Echidna.Types.Config (Env(..))
import Echidna.Types.Worker (CampaignEvent(Failure))
import Echidna.Utility (firstLine)
import Echidna.Worker (pushCampaignEvent)

-- | How many errors a campaign may have, those of all classes together.
maxUnexpectedErrors :: Int
maxUnexpectedErrors = 100

-- | The class of an error: the name of its type without the module, such as @IOException@,
-- @ErrorCall@ or @ExecException@. So it has nothing in it that is private or
-- different each time, and there are only a few.
classifyException :: SomeException -> String
classifyException (SomeException e) = show (typeOf e)

-- | Count an error and tell it in the log: the first three of a class, and then those at
-- powers of ten. The text says what was done when it came. From 'maxUnexpectedErrors' on
-- this ends the campaign with 'abortCampaign', and the caller goes on until it is stopped: an
-- exception would only start a worker again, or end a thread beside the workers without a word.
--
-- Two kinds of errors are not counted but thrown again. Who ends a thread from outside does not
-- want it to go on. And after an 'Evm2Error' a worker needs a new machine, which it gets when it
-- is started again.
noteUnexpectedError :: Env -> String -> SomeException -> IO ()
noteUnexpectedError env place e
  | isJust (fromException @SomeAsyncException e) || isJust (fromException @Evm2Error e) = throwIO e
  | otherwise = do
      (cls, ofClass, total) <- countError env.unexpectedErrors e
      when (ofClass <= 3 || ofClass `elem` takeWhile (<= ofClass) (iterate (* 10) 10)) $
        pushCampaignEvent env $ Failure $ place <> " (" <> cls <> "): " <> firstLine (hideRpcOf env $ displayException e)
          <> if ofClass > 3 then " (" <> show ofClass <> " times)" else ""
      when (total >= maxUnexpectedErrors) $ do
        abort <- readIORef env.abortCampaign
        abort $ "too many unexpected errors (" <> show total <> ", last: " <> cls <> ")"

-- | Count an error. Gives its class, how many there are of all classes, and whether that
-- reaches the limit in the second argument.
recordUnexpectedError :: IORef (Map String Int) -> Int -> SomeException -> IO (String, Int, Bool)
recordUnexpectedError ref limit e = do
  (cls, _, total) <- countError ref e
  pure (cls, total, total >= limit)

-- | The class of the error, how many there are of it now, and how many of all classes.
countError :: IORef (Map String Int) -> SomeException -> IO (String, Int, Int)
countError ref e = atomicModifyIORef' ref $ \before ->
  let !after = Map.insertWith (+) cls 1 before
      !ofClass = Map.findWithDefault 0 cls after
      !total = sum after
  in (after, (cls, ofClass, total))
  where cls = classifyException e

-- | How many errors of each class there were, the most frequent first.
errorSummary :: Env -> IO [(String, Int)]
errorSummary env = sortOn (Down . snd) . Map.toList <$> readIORef env.unexpectedErrors

-- | A line for the report at the end, if there were any.
ppUnexpectedErrors :: Env -> IO [String]
ppUnexpectedErrors env = do
  errs <- errorSummary env
  pure [ "Unexpected errors: " <> intercalate ", " [ cls <> " (" <> show n <> ")" | (cls, n) <- errs ] | not (null errs) ]
