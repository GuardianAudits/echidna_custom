{-# LANGUAGE DeriveAnyClass #-}

-- | Replaying known breaks on another build of the suite, to see which of them
-- are still there.
module Echidna.Cluster.Replay
  ( BreakReplay(..)
  , replayBreak
  , replayServer
  , checkLines
  , referenceFile
  , replayedFile
  ) where

import Control.Exception (throwIO)
import Control.Monad (foldM, forM_, unless, when)
import Control.Monad.Reader (liftIO, runReaderT)
import Data.Aeson (FromJSON, ToJSON, encodeFile)
import Data.ByteString qualified as BS
import Data.Char (isAlphaNum, isDigit)
import Data.IORef
import Data.List (nub, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient)
import GHC.Generics (Generic)
import System.Directory (renameFile)
import System.FilePath ((</>), (<.>))
import System.IO (hFlush, stdout)
import UnliftIO.Exception (tryAny)

import EVM.Dapp (DappInfo(..))
import EVM.Solidity (SourceCache(..))
import EVM.Types (Expr(LitAddr), VM(..))
import EVM.Types qualified as EVM (Env(..))

import Echidna.Cluster.BreakKey (withoutNumbers)
import Echidna.Cluster.Breaks (failedAssertion, handlerOf, lastOutcome)
import Echidna.Cluster.Hub.Log (parseLog)
import Echidna.Cluster.Hub.State (LogRecord(..), StoredBreak(..))
import Echidna.Cluster.Points (isolatedCall)
import Echidna.Cluster.Protocol (BuildReference(..))
import Echidna.Cluster.Setup (buildReference)
import Echidna.Output.Source (CoverageSnapshot(..), snapshotCoverage, srcMapResults)
import Echidna.Types.Cluster
import Echidna.Types.Config (Env(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))

-- | What the last call of a break's full sequence does now.
data BreakReplay = BreakReplay
  { failure :: !(Maybe FailedCall)
    -- ^ Set if it fails an assertion
  , outcome :: !Text
    -- ^ How it ends, "no revert" if it succeeds
  , reachedCheck :: !(Maybe Bool)
    -- ^ Whether it executes a source line with the check that failed; not
    -- known if no line can be told from the reason
  } deriving (Eq, Show, Generic, ToJSON, FromJSON)

-- | 'Left' if this break is not about an assertion of its last call, or its
-- calls cannot be made on this build.
replayBreak :: Env -> BreakCollector -> BreakReport -> IO (Either Text BreakReplay)
replayBreak env collector report
  | null report.txs = pure (Left "it has no calls")
  | handlerOf (last report.txs) /= report.handler = pure (Left "it is not about an assertion in a call")
  | not (all deployed report.txs) = pure (Left "a contract that it calls is not deployed any more")
  | otherwise = flip runReaderT env $ do
      before <- foldM (\vm tx -> snd <$> isolatedCall (const (pure ())) vm tx) collector.initialVm (init report.txs)
      logsRef <- liftIO $ newIORef []
      let target = last report.txs
      (covered, after) <- isolatedCall (\vm -> let !logs = vm.logs in writeIORef logsRef logs) before target
      callLogs <- liftIO $ readIORef logsRef
      failed <- failedAssertion collector callLogs target after
      snapshot <- liftIO $ snapshotCoverage covered
      let hits = srcMapResults env.sourceCache snapshot.merged (Map.elems env.dapp.solcByName)
          executed (file, line) = maybe False (Map.member line) (Map.lookup file hits)
      pure $ Right BreakReplay
        { failure = snd <$> failed
        , outcome = lastOutcome after
        , reachedCheck = any executed <$> (checkLines (Map.elems env.sourceCache.files) =<< report.reason) }
  where
  deployed tx = case tx.call of
    NoCall -> True
    _ -> LitAddr tx.dst `Map.member` collector.initialVm.env.contracts

-- | The source lines of the statements with the check behind a reason. The
-- suite may put values around the text, or build it from several pieces, so
-- this goes by the longest beginning or end of the reason that the sources
-- have. If a constant holds the text, the lines are those that use the constant.
checkLines :: [(FilePath, BS.ByteString)] -> Text -> Maybe [(FilePath, Int)]
checkLines files reason = listToMaybe $ filter (not . null) $ map linesOf pieces
  where
  sources = [ (file, zip [1 ..] (T.lines (decodeUtf8Lenient content))) | (file, content) <- files ]
  -- not so short that it could be about anything
  pieces = [ text | text <- sortOn (negate . T.length) (beginnings <> ends)
                  , T.length (T.drop 1 text) >= 12 || T.length (T.drop 1 text) >= 4 && T.any isDigit text ]
  beginnings = [ "\"" <> T.unwords (take n ws) | n <- [1 .. length ws] ]
  ends = [ "\"" <> T.unwords (drop n ws) <> "\"" | n <- [0 .. length ws - 1] ]
  -- "Invalid: 1!=2, reason: ..." has nothing else in front
  ws = T.words $ fst $ T.breakOn "#" $ snd $ T.breakOnEnd "reason: " $ withoutNumbers reason
  linesOf text =
    let places = [ (file, n, line) | (file, content) <- sources, (n, line) <- content
                                   , text `T.isInfixOf` line, not (isComment line) ]
        names = [ name | (_, _, line) <- places, Just name <- [constant line] ]
        uses = [ (file, n) | not (null names), (file, content) <- sources, (n, line) <- content
                           , isNothing (constant line), not (isComment line), any (`elem` identifiers line) names ]
    in nub $ concatMap statement $ if null uses then [ (file, n) | (file, n, _) <- places ] else uses
  -- a call that is spread over lines has its code on any of them
  statement (file, n) =
    let content = maybe [] (map snd) (lookup file sources)
        (above, below) = splitAt (n - 1) content
        begins = takeWhile (not . endsBefore) (reverse above)
        goesOn = length (takeWhile (not . T.isInfixOf ";") below)
    in [ (file, l) | l <- [n - length begins .. min (length content) (n + goesOn)] ]
  -- the line before a statement: the end of another one, or its condition
  endsBefore line = T.null stripped || isComment line || T.last stripped `elem` (";{}" :: String)
    || any (`elem` identifiers stripped) ["if", "else", "for", "while"]
    where stripped = T.strip (fst (T.breakOn "//" line))
  isComment line = any (`T.isPrefixOf` T.stripStart line) ["//", "*", "/*"]
  identifiers = T.split (\c -> not (isAlphaNum c || c == '_' || c == '$'))
  -- the name in: string internal constant NAME = "text";
  constant line = case T.breakOn "=" line of
    (declared, value) | not (T.null value), "constant" `elem` identifiers declared ->
      listToMaybe (reverse (filter (not . T.null) (identifiers declared)))
    _ -> Nothing

referenceFile, replayedFile :: FilePath
referenceFile = "reference.json"
replayedFile = "replayed.json"

-- | Serve one update of a cluster from a deployed suite. First write what
-- shards of this build have to match. Then replay the breaks of the hub logs
-- named on standard input, one path per line, and write the results at the
-- end of the input. The first log can come long before the last one, so that
-- little is left to do when the shards are stopped.
replayServer :: Env -> FilePath -> IO ()
replayServer env dir = do
  collector <- maybe (throwIO $ userError "no collector for breaks") pure env.breakCollector
  build <- buildReference env collector.initialVm
  when (isNothing build.stateHash) $ throwIO $ userError "the initial state of the new build has no hash"
  replace referenceFile build
  paths <- lines <$> getContents
  done <- newIORef (mempty :: Map Text (Either Text BreakReplay))
  forM_ paths $ \path -> do
    (records, _) <- parseLog <$> BS.readFile path >>= either (throwIO . userError) pure
    forM_ [ stored.break' | LogBreak { stored } <- records ] $ \b -> do
      known <- Map.member b.breakId <$> readIORef done
      unless known $ do
        result <- tryAny (replayBreak env collector b) >>= \case
          Left e -> pure $ Left $ "the replay failed: " <> T.pack (takeWhile (/= '\n') (show e))
          Right r -> pure r
        modifyIORef' done (Map.insert b.breakId result)
        putStrLn $ "replayed " <> T.unpack b.breakId <> ": " <> show result
        hFlush stdout
  readIORef done >>= replace replayedFile
  where
  replace :: ToJSON a => FilePath -> a -> IO ()
  replace name content = do
    encodeFile (dir </> name <.> "tmp") content
    renameFile (dir </> name <.> "tmp") (dir </> name)
