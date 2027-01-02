-- | Errors that nobody expected and after which Echidna goes on. They are counted by their
-- class, the log has the first of each, and when many come in a short time the campaign ends and
-- does not go on as if nothing were wrong.
module Echidna.Errors
  ( classifyException
  , noteUnexpectedError
  , errorSummary
  , ppUnexpectedErrors
  , ppErrorCount
  ) where

import Control.Exception (Exception(..), SomeAsyncException, SomeException(..), throwIO)
import Control.Monad (when)
import Data.Functor ((<&>))
import Data.IORef (atomicModifyIORef', readIORef)
import Data.List (intercalate, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Ord (Down(..))
import Data.Typeable (typeOf)

import Echidna.Evm2 (Evm2Error)
import Echidna.Onchain (hideRpcOf)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Errors (ErrorState(..), addError, isBurst)
import Echidna.Types.Worker (CampaignEvent(Failure))
import Echidna.Utility (firstLine)
import Echidna.Worker (pushCampaignEvent)

-- | The class of an error: the name of its type without the module, such as @IOException@,
-- @ErrorCall@ or @ExecException@. So it has nothing in it that is private or
-- different each time, and there are only a few.
classifyException :: SomeException -> String
classifyException (SomeException e) = show (typeOf e)

-- | Count an error and tell it in the log: the first three of a class, and then those at
-- powers of ten. The text says what was done when it came. When 'maxUnexpectedErrors' of them
-- came within 'unexpectedErrorWindow' this ends the campaign with 'abortCampaign', and the caller
-- goes on until it is stopped: an exception would only start a worker again, or end a thread beside
-- the workers without a word. Errors that come now and then never end it, however many they are in
-- some days. In a 'deterministic' campaign the window is ignored and 'maxUnexpectedErrors' is a
-- total count, so the stop does not depend on the speed of the machine.
--
-- Two kinds of errors are not counted but thrown again. Who ends a thread from outside does not
-- want it to go on. And after an 'Evm2Error' a worker needs a new machine, which it gets when it
-- is started again.
noteUnexpectedError :: Env -> String -> SomeException -> IO ()
noteUnexpectedError env place e
  | isJust (fromException @SomeAsyncException e) || isJust (fromException @Evm2Error e) = throwIO e
  | otherwise = do
      now <- env.errorClock
      errors <- atomicModifyIORef' env.unexpectedErrors $ \before -> let after = addError limit now cls before in (after, after)
      let ofClass = Map.findWithDefault 0 cls errors.byClass
      when (ofClass <= 3 || ofClass `elem` takeWhile (<= ofClass) (iterate (* 10) 10)) $
        pushCampaignEvent env $ Failure $ place <> " (" <> cls <> "): " <> firstLine (hideRpcOf env $ displayException e)
          <> if ofClass > 3 then " (" <> show ofClass <> " times)" else ""
      if conf.deterministic
        then when (limit > 0 && errors.total >= limit) $ do
          abort <- readIORef env.abortCampaign
          abort $ "too many unexpected errors (" <> show errors.total <> " in all, last: " <> cls <> ")"
        else when (isBurst limit window now errors) $ do
          abort <- readIORef env.abortCampaign
          abort $ "too many unexpected errors (" <> show limit <> " within " <> show window <> " seconds, "
            <> show errors.total <> " in all, last: " <> cls <> ")"
  where
  conf = env.cfg.campaignConf
  limit = conf.maxUnexpectedErrors
  window = conf.unexpectedErrorWindow
  cls = classifyException e

-- | How many errors of each class there were, the most frequent first.
errorSummary :: Env -> IO [(String, Int)]
errorSummary env = sortOn (Down . snd) . Map.toList . (.byClass) <$> readIORef env.unexpectedErrors

-- | A line for the report at the end, if there were any.
ppUnexpectedErrors :: Env -> IO [String]
ppUnexpectedErrors env = do
  errs <- errorSummary env
  pure [ "Unexpected errors: " <> intercalate ", " [ cls <> " (" <> show n <> ")" | (cls, n) <- errs ] | not (null errs) ]

-- | The same for the status line, without the classes: nobody has to wait for the end to see them.
ppErrorCount :: Env -> IO String
ppErrorCount env = readIORef env.unexpectedErrors <&> \errors ->
  if errors.total == 0 then "" else ", unexpected errors: " <> show errors.total
