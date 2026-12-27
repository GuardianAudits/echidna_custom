module Echidna.Utility where

import Data.Char (isSpace)
import Data.List (find)
import Control.Exception (AsyncException(..), catch, throwIO)
import Control.Monad (unless)
import Control.Monad.Catch (bracket)
import Data.String.AnsiEscapeCodes.Strip.Text (stripAnsiEscapeCodes)
import Data.Text (Text)
import Data.Time (diffUTCTime, getCurrentTime, zonedTimeToLocalTime, LocalTime, getZonedTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import System.Directory (getDirectoryContents, getCurrentDirectory, setCurrentDirectory)
import System.IO (hFlush, stdout)

measureIO :: Bool -> String -> IO b -> IO b
measureIO quiet message action = do
  unless quiet $ do
    prefix <- timePrefix <$> getTimestamp
    putStr (prefix <> message  <> "... ") >> hFlush stdout
  t0 <- getCurrentTime
  ret <- action
  t1 <- getCurrentTime
  unless quiet $ putStrLn $ "Done! (" <> show (diffUTCTime t1 t0) <> ")"
  pure ret

-- | For a report that may take more memory than the run is allowed (@+RTS -M@).
-- Without this the program would end here with an error. It must run in the main
-- thread, for that is the one that is told.
ifItFits :: String -> IO () -> IO () -> IO ()
ifItFits what save undo = save `catch` \case
  HeapOverflow -> do
    undo
    putStrLn $ "\n" <> what <> " is NOT saved: it needs more memory than this run may take (+RTS -M)"
  other -> throwIO other

getTimestamp :: IO LocalTime
getTimestamp =
  zonedTimeToLocalTime <$> getZonedTime

timePrefix :: LocalTime -> String
timePrefix time =
  "[" <> formatTime defaultTimeLocale "%F %T.%2q" time <> "] "

applyAnsiColor :: Bool -> Text -> Text
applyAnsiColor True  = id
applyAnsiColor False = stripAnsiEscapeCodes

listDirectory :: FilePath -> IO [FilePath]
listDirectory path = filter f <$> getDirectoryContents path
  where f filename = filename /= "." && filename /= ".."

withCurrentDirectory
  :: FilePath  -- ^ Directory to execute in
  -> IO a      -- ^ Action to be executed
  -> IO a
withCurrentDirectory dir action =
  bracket getCurrentDirectory setCurrentDirectory $ \_ -> do
    setCurrentDirectory dir
    action

-- | The first line of an error that says something.
firstLine :: String -> String
firstLine = maybe "" (take 200) . find (any (not . isSpace)) . lines
