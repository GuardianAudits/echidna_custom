-- | What becomes of a sequence on which evm2 and hevm do not agree. hevm has
-- the last word, so nothing is reported, but each such sequence is a mistake in
-- one of the engines: it goes to the folder @unconfirmed@ in the corpus folder,
-- with a note that says where they part.
module Echidna.Unconfirmed (askHevm, checkInHevm) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, evaluate, handle, throwIO, try)
import Control.DeepSeq (force)
import Control.Monad (unless, when)
import Control.Monad.Reader (ReaderT, runReaderT)
import Data.Aeson (encode, encodeFile)
import Data.Bifunctor (first)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Functor ((<&>))
import Data.Hashable (hash)
import Data.IORef (atomicModifyIORef')
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Version (showVersion)
import Paths_echidna (version)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), (<.>))
import System.IO (hPutStrLn, stderr)
import UnliftIO.Exception (SomeException, tryAny)

import EVM.Types (Expr(ConcreteBuf), VM(..), VMResult(..), VMType(Concrete))

import Echidna.Evm2 (callName, countNote, noteChecked, noteUnconfirmed, sameOutcome)
import Echidna.Exec (execTx)
import Echidna.Minimize.Replay (execFast, newQueriesWithFFI, privateEnv)
import Echidna.Onchain (redactRpcPaths)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Engine (engineName)
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (Tx)

-- | How a call ended, and the state after it
type End = (VMResult Concrete, VM Concrete)

-- | Ask hevm about a failure that evm2 found: run the sequence there from its
-- start, and then the question. If hevm does not confirm the failure, the
-- question also gives what hevm says instead, and the sequence is kept.
askHevm
  :: Env -> Evm2
  -> VM Concrete -- ^ Before the sequence
  -> [Tx]
  -> VM Concrete -- ^ After the sequence, in evm2
  -> String      -- ^ What failed
  -> String      -- ^ What evm2 says
  -> (VM Concrete -> ReaderT Env IO (a, Maybe String))
  -> IO a
askHevm env evm2 vm0 txs evm2End what evm2Says question = do
  (ends, stopped) <- runAll vm0 txs
  let hevmEnd = last (vm0 : map snd ends)
      whereItStopped = stopped <&> \e -> (length ends + 1, txs !! length ends, ["hevm " <> stoppedBy env e])
  answer <- maybe (tryAny $ runReaderT (question hevmEnd) env) (pure . Left) stopped
  let unconfirmed hevmSays = do
        noteUnconfirmed evm2 what
        keep env evm2 txs ("hevm does not confirm the " <> what) $ do
          firstCall <- maybe ["no call ends differently when evm2 runs the sequence once more" | not (null txs)] describe . (<|> whereItStopped) <$> firstDifference ends
          -- the first difference is not always the one that made the test fail
          let lastCall = case (answer, sameOutcome (asEnd evm2End) (asEnd hevmEnd)) of
                (Left _, _) -> []
                (_, []) -> ["after the last call: no difference, only the check of the test differs"]
                (_, differences) -> "after the last call, when the test failed (evm2 / hevm)" : indented differences
          pure $ ["evm2: " <> evm2Says, "hevm: " <> hevmSays] <> firstCall <> lastCall
  case answer of
    Right (a, hevmSays) -> a <$ mapM_ unconfirmed hevmSays
    Left e -> unconfirmed (stoppedBy env e) >> throwIO e
  where
  -- how each call ended in hevm, and why hevm stopped if it did
  runAll _ [] = pure ([], Nothing)
  runAll vm (tx : rest) = tryAny (runReaderT (execTx vm tx) env) >>= \case
    Right end -> first (end :) <$> runAll (snd end) rest
    Left e -> pure ([], Just e)
  firstDifference ends = do
    private <- privateEnv env
    queries <- newQueriesWithFFI
    findDifference env (flip sameOutcome) (execFast (Just evm2) private queries) vm0 (zip txs ends)
  asEnd vm = (fromMaybe (VMSuccess (ConcreteBuf "")) vm.result, vm)

-- | Run in hevm what evm2 ran, from the same state, and report the first call
-- that ends differently. The environment is a private one, so nothing of this
-- run is kept: no coverage, no tests.
checkInHevm :: Env -> Evm2 -> VM Concrete -> [(Tx, End)] -> IO ()
checkInHevm env evm2 vm0 calls = do
  private <- privateEnv env
  difference <- findDifference env sameOutcome (\vm tx -> runReaderT (execTx vm tx) private) vm0 calls
  noteChecked evm2 difference
  mapM_ (keep env evm2 (fst <$> calls) "a sequence of evm2 ends differently in hevm" . pure . describe) difference

type Difference = (Int, Tx, [String])

-- | Run calls in one engine and compare them with how they ended in the other,
-- up to the first call that ends differently.
findDifference :: Env -> (End -> End -> [String]) -> (VM Concrete -> Tx -> IO End) -> VM Concrete -> [(Tx, End)] -> IO (Maybe Difference)
findDifference env compared run = go 1
  where
  go _ _ [] = pure Nothing
  go n vm ((tx, known) : rest) = do
    answer <- tryAny $ do
      end <- run vm tx
      differences <- evaluate $ force $ compared known end
      pure (differences, snd end)
    case answer of
      Right ([], vm') -> go (n + 1) vm' rest
      Right (differences, _) -> pure $ Just (n, tx, differences)
      Left e -> pure $ Just (n, tx, ["hevm " <> stoppedBy env e])

describe :: Difference -> [String]
describe (n, tx, differences) =
  ("first call that ends differently: call " <> show n <> ", " <> callName tx <> " (evm2 / hevm)")
    : indented differences

indented :: [String] -> [String]
indented = map ("  " <>) . take 20

-- | The error of a call, without the address of an RPC.
stoppedBy :: Env -> SomeException -> String
stoppedBy env e
  | any ((`T.isInfixOf` text) . host) urls = "stopped: an RPC request failed"
  | otherwise = "stopped: " <> T.unpack (T.take 1000 text)
  where
  text = redactRpcPaths urls (T.pack (show e))
  urls = maybeToList env.cfg.rpcUrl <> env.cfg.fallbackRpcUrls
  host = T.takeWhile (/= ':') . T.takeWhileEnd (/= '@') . T.takeWhile (/= '/') . T.drop 3 . snd . T.breakOn "://"

-- | Write a sequence in the corpus format, and a note with the same name. The
-- same sequence with the same cause is written once. A test that fails before
-- any call has only the note. If there is no corpus folder, or it cannot be
-- written, both go to the log.
keep :: Env -> Evm2 -> [Tx] -> String -> IO [String] -> IO ()
keep env evm2 txs cause details = case env.cfg.campaignConf.corpusDir of
  Nothing -> do
    new <- atomicModifyIORef' evm2.printed $ \seen -> (Set.insert ident seen, ident `Set.notMember` seen)
    when new $ printed "no corpusDir"
  Just dir -> do
    let folder = dir </> "unconfirmed"
        name = show (abs ident)
        file = folder </> name <.> "txt"
        noteFile = folder </> name <.> "md"
    known <- doesFileExist noteFile
    unless known $ do
      text <- note $ if null txs
        then "There is no file with calls: the test fails in the state after the deployment. To see it again, run with engine: compare"
        else "To see it again: copy " <> name <> ".txt to the folder coverage of an empty corpus folder, and run with that and engine: compare"
      written <- try $ do
        createDirectoryIfMissing True folder
        unless (null txs) $ encodeFile file txs
        -- last, because it says that the sequence is there
        BS8.writeFile noteFile text
      case written of
        Left (e :: IOException) -> printed (show e)
        Right () -> do
          _ <- countNote evm2 $ "evm2: sequences on which the engines differ, kept in " <> folder
          hPutStrLn stderr $ "evm2: " <> cause <> ", kept: " <> (if null txs then noteFile else file)
  where
  ident = hash (cause, txs)
  note end = do
    lines' <- details
    let conf = env.cfg.campaignConf
        settings = "engine: " <> T.unpack (engineName conf.engine) <> ", engineCheck: " <> show conf.engineCheck
          <> ", testMode: " <> env.cfg.solConf.testMode <> ", allowFFI: " <> show env.cfg.solConf.allowFFI
          <> ", rpcBlock: " <> maybe "none" show env.cfg.rpcBlock
    pure $ encodeUtf8 $ T.pack $ unlines $
      [cause, "", show (length txs) <> " calls"] <> lines' <> ["", settings, "Echidna " <> showVersion version, end]
  printed why = do
    n <- countNote evm2 "evm2: sequences on which the engines differ, printed above, not kept in a folder"
    text <- note "The sequence, in the format of the corpus:"
    -- In one piece, so that lines of other workers do not get into it. The log
    -- can be on the same full disk, and that must not end the worker.
    handle (\(_ :: IOException) -> pure ()) $ BS8.hPutStr stderr $ (if n == 1 then "evm2: sequences on which the engines differ are printed here: " <> encodeUtf8 (T.pack why) <> "\n" else "")
      <> text <> LBS.toStrict (encode txs) <> "\n\n"
