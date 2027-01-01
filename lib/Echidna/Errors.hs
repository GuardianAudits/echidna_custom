-- | Errors that nobody expected and after which Echidna goes on. They are counted by their
-- class, the log has the first of each, and when there are too many the campaign does not go
-- on as if nothing were wrong.
module Echidna.Errors
  ( UnexpectedErrorLimitExceeded(..)
  , maxUnexpectedErrors
  , classifyException
  , noteUnexpectedError
  , recordUnexpectedError
  , errorSummary
  , ppUnexpectedErrors
  ) where

import Control.Exception (Exception(..), SomeException(..), throwIO)
import Control.Monad (when)
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.List (intercalate, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Ord (Down(..))
import Data.Typeable (typeOf)

import Echidna.Onchain (hideRpcOf)
import Echidna.Types.Config (Env(..))
import Echidna.Types.Worker (CampaignEvent(Failure))
import Echidna.Utility (firstLine)
import Echidna.Worker (pushCampaignEvent)

-- | There were 'maxUnexpectedErrors'. It has the class of the last one and their number.
data UnexpectedErrorLimitExceeded = UnexpectedErrorLimitExceeded String Int
  deriving (Show, Eq)

instance Exception UnexpectedErrorLimitExceeded where
  displayException (UnexpectedErrorLimitExceeded cls total) =
    "too many unexpected errors: " <> show total <> ", the last one was " <> cls

-- | How many errors a campaign may have, those of all classes together.
maxUnexpectedErrors :: Int
maxUnexpectedErrors = 100

-- | The class of an error: the name of its type without the module, such as @IOException@,
-- @ErrorCall@, @Evm2Error@ or @ExecException@. So it has nothing in it that is private or
-- different each time, and there are only a few.
classifyException :: SomeException -> String
classifyException (SomeException e) = show (typeOf e)

-- | Count an error and tell it in the log: the first three of a class, and then those at
-- powers of ten. The text says what was done when it came. From 'maxUnexpectedErrors' on
-- this throws 'UnexpectedErrorLimitExceeded', each time. Give it only errors of the action
-- itself (@tryAny@): who ends a thread from outside does not want it to go on.
noteUnexpectedError :: Env -> String -> SomeException -> IO ()
noteUnexpectedError env place e = do
  (cls, ofClass, total) <- countError env.unexpectedErrors e
  when (ofClass <= 3 || ofClass `elem` takeWhile (<= ofClass) (iterate (* 10) 10)) $
    pushCampaignEvent env $ Failure $ place <> " (" <> cls <> "): " <> firstLine (hideRpcOf env $ displayException e)
      <> if ofClass > 3 then " (" <> show ofClass <> " times)" else ""
  when (total >= maxUnexpectedErrors) $ throwIO $ UnexpectedErrorLimitExceeded cls total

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
