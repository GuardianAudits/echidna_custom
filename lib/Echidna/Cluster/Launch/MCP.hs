-- | A run for an agent: @echidna --cluster-mcp RUN@ speaks MCP over standard
-- input and output. It opens no port, so from another host it is started
-- through ssh. It only reads what --cluster-status reads.
module Echidna.Cluster.Launch.MCP
  ( McpCommand
  , mcpParser
  , serveMcp
  , answer
  , describeBreak
  ) where

import Control.Monad (filterM, unless)
import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BSC
import Data.ByteString.Lazy.Char8 qualified as LBS
import Data.Char (isSpace)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8Lenient, encodeUtf8)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Options.Applicative (Parser, help, long, metavar, strOption)
import System.Directory (doesFileExist, listDirectory)
import System.Exit (ExitCode(..))
import System.FilePath ((</>), (<.>))
import System.IO (hFlush, isEOF, stdin, stdout)
import UnliftIO.Exception (tryAny)

import Echidna.Cluster.Hub.Files (breakFile)
import Echidna.Cluster.Hub.State (LogRecord(..), StoredBreak(..))
import Echidna.Cluster.Launch
import Echidna.Pretty (ppTxCall)
import Echidna.Types.Cluster (BreakReport(..))
import Echidna.Types.Tx (Tx(..), TxCall(..))

data McpCommand = McpCommand String (Maybe FilePath)

mcpParser :: Parser McpCommand
mcpParser = McpCommand
  <$> strOption (long "cluster-mcp" <> metavar "RUN"
        <> help "Let an agent read a cluster: MCP over standard input and output. RUN can be 'latest'")
  <*> runsDirParser

-- | Until the other side closes the connection.
serveMcp :: McpCommand -> IO ExitCode
serveMcp (McpCommand run dir) = do
  restrictFiles
  loop
  where
  loop = isEOF >>= \case
    True -> pure ExitSuccess
    False -> do
      line <- BSC.hGetLine stdin
      unless (T.all isSpace (decodeUtf8Lenient line)) $
        answer (callTool dir run) line >>= mapM_ (\reply -> LBS.putStrLn (encode reply) >> hFlush stdout)
      loop

-- | The answer to a message, none to a notification.
answer :: (Text -> Value -> IO (Either Text Text)) -> ByteString -> IO (Maybe Value)
answer tool line = case eitherDecodeStrict' line of
  Left _ -> pure $ Just $ failed Null (-32700) "not JSON"
  Right message -> case (field "method" message, field "id" message) of
    (Nothing, ident) -> pure $ (\i -> failed i (-32600) "no method") <$> ident
    (Just _, Nothing) -> pure Nothing
    (Just method, Just ident) -> Just <$> request ident method (fromMaybe Null (field "params" message))
  where
  request :: Value -> Text -> Value -> IO Value
  request ident method params = case method of
    "initialize" -> pure $ result ident
      [ "protocolVersion" .= version (field "protocolVersion" params)
      , "capabilities" .= object ["tools" .= object []]
      , "serverInfo" .= object ["name" .= ("echidna-cluster" :: Text), "version" .= ("1" :: Text)]
      , "instructions" .= ("A running or finished Echidna cluster. Nothing here changes it." :: Text) ]
    "ping" -> pure $ result ident []
    "tools/list" -> pure $ result ident ["tools" .= tools]
    "tools/call" | Just name <- field "name" params, name `elem` map toolName tools -> do
      r <- tryAny $ tool name (fromMaybe (object []) (field "arguments" params))
      let (bad, text) = case r of
            Left e -> (True, T.pack (oneLine (show e)))
            Right (Left why) -> (True, why)
            Right (Right text') -> (False, text')
      pure $ result ident
        [ "content" .= [object ["type" .= ("text" :: Text), "text" .= text]], "isError" .= bad ]
    "tools/call" -> pure $ failed ident (-32602) "unknown tool"
    _ -> pure $ failed ident (-32601) "unknown method"
  version asked = case asked of
    Just v | v `elem` versions -> v
    _ -> last versions
  versions = ["2024-11-05", "2025-03-26", "2025-06-18"] :: [Text]
  toolName t = fromMaybe "" (field "name" t) :: Text

result :: Value -> [Pair] -> Value
result ident content = object ["jsonrpc" .= ("2.0" :: Text), "id" .= ident, "result" .= object content]

failed :: Value -> Int -> Text -> Value
failed ident code message = object
  ["jsonrpc" .= ("2.0" :: Text), "id" .= ident, "error" .= object ["code" .= code, "message" .= message]]

tools :: [Value]
tools =
  [ tool "get_status" "The shards of the run: host, state, calls per second, coverage, shared sequences and breaks." [] []
  , tool "list_breaks" "All breaks, one per handler and reason, with their group ID, hits, shards and lengths." [] []
  , tool "get_break" "One break: its failure, the events of the failing call, and the calls that lead to it."
      [ "group" .= object ["type" .= ("string" :: Text), "description" .= ("Group ID from list_breaks" :: Text)]
      , "sequence" .= object
          [ "type" .= ("string" :: Text), "enum" .= (["minimized", "full"] :: [Text])
          , "description" .= ("Default: the minimized sequence if there is one" :: Text) ] ]
      ["group"]
  ]
  where
  tool :: Text -> Text -> [Pair] -> [Text] -> Value
  tool name description properties required = object
    [ "name" .= name, "description" .= description
    , "inputSchema" .= object
        [ "type" .= ("object" :: Text), "properties" .= object properties, "required" .= required
        , "additionalProperties" .= False ]
    , "annotations" .= object ["readOnlyHint" .= True] ]

-- | Reads the manifest every time: after --cluster-sync it names another build.
callTool :: Maybe FilePath -> String -> Text -> Value -> IO (Either Text Text)
callTool dir run name arguments = do
  root <- runsRoot dir
  chosen <- if run == "latest" then latestRun root else pure (Just run)
  case chosen of
    Just r | plainName r -> readManifest (root </> r) >>= \case
      Left why -> pure $ Left $ T.pack why
      Right m -> do
        let home = generationDir (root </> r) m.generation
        case name of
          "get_status" -> Right . lined . fst <$> describeStatus home m
          "list_breaks" -> Right . lined . (("run " <> r) :) . showBreaks <$> breaksOfRun home m
          _ -> do
            summary <- breaksOfRun home m
            let group = fromMaybe "" (field "group" arguments)
                idents = map encodeUtf8 $ maybe [] breaksOf (findGroup summary group)
            records <- if null idents then pure [] else recordsOfRun home m (\line -> any (`BS.isInfixOf` line) idents)
            case describeBreak summary records group (field "sequence" arguments == Just ("full" :: Text)) of
              Left why -> pure (Left why)
              Right (shard, file, text) -> do
                let places = [ home </> "hub" </> "breaks" </> file, home </> "results" </> T.unpack shard </> "state" </> "breaks" </> file ]
                found <- filterM doesFileExist places
                pure $ Right $ text <> lined [ "to replay, in the corpus format: " <> f | f <- take 1 found ]
    _ -> pure $ Left "no such run"
  where lined = T.pack . unlines

-- | The names begin with the time of the start.
latestRun :: FilePath -> IO (Maybe String)
latestRun root = do
  names <- filter plainName <$> listDirectory root
  runs <- filterM (\n -> doesFileExist (root </> n </> "run.json")) names
  pure $ listToMaybe $ reverse $ sortOn id runs

findGroup :: Value -> Text -> Maybe Value
findGroup summary group = listToMaybe
  [ g | key <- ["breaks", "breaks_with_unknown_reason"], g <- fromMaybe [] (field key summary), field "group" g == Just group ]

-- | The breaks of a group whose sequences are shown: the shortest, and the one
-- with the shortest minimized sequence.
breaksOf :: Value -> [Text]
breaksOf g = [ ident | key <- ["shortest", "minimized"], Just ident <- [field key g >>= field "break"] ]

-- | The break as text, with the shard that has it and its file under breaks/.
describeBreak :: Value -> [LogRecord] -> Text -> Bool -> Either Text (Text, FilePath, Text)
describeBreak summary records group full = do
  g <- maybe (Left "no such group, see list_breaks") Right (findGroup summary group)
  let shortest = field "shortest" g >>= field "break" :: Maybe Text
      minimized = if full then Nothing else do
        ident <- field "minimized" g >>= field "break" :: Maybe Text
        txs <- listToMaybe $ sortOn length [ txs | LogMinimized { breakId, txs } <- records, breakId == ident ]
        pure (ident, txs)
      wanted = maybe shortest (Just . fst) minimized
  stored <- maybe (Left "its sequence is not stored yet") Right $ listToMaybe
    [ stored | LogBreak { stored } <- records, Just stored.break'.breakId == wanted ]
  let b = stored.break'
      calls = maybe b.txs snd minimized
      name = breakFile b.handler b.breakId <.> "txt"
      file = maybe ("reproducers" </> name) (const $ "minimized" </> "reproducers" </> name) minimized
  pure (stored.shard, file, T.unlines $
    [ "handler: " <> b.handler
    , "reason: " <> fromMaybe "unknown" b.reason
    , "outcome: " <> b.outcome
    , "found: " <> T.pack (formatTime defaultTimeLocale "%F %T UTC" (posixSecondsToUTCTime (realToFrac b.foundAt))) <> " by " <> stored.shard <> maybe "" (\how -> " (" <> how <> ")") b.foundHow
    , "hits: " <> T.pack (show (fromMaybe 0 (field "hits" g) :: Int))
    , "", "events of the failing call:" ] <> map ("  " <>) b.logs <>
    [ "", (if null minimized then "full" else "minimized") <> " sequence, " <> T.pack (show (length calls)) <> " calls, the last one fails:" ] <>
    [ T.pack (show i) <> ". " <> describeCall tx | (i, tx) <- zip [1 :: Int ..] calls ] <> [""])

describeCall :: Tx -> Text
describeCall tx = T.pack $ ppTxCall mempty tx.call
  <> (case tx.call of { NoCall -> ""; _ -> " from " <> show tx.src })
  <> (if tx.value == 0 then "" else " with value " <> show (toInteger tx.value))
  <> (case tx.delay of
        (0, 0) -> ""
        (time, blocks) -> ", after " <> show (toInteger time) <> " s and " <> show (toInteger blocks) <> " blocks")
