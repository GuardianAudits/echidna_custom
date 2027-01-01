-- | What becomes of a sequence on which evm2 and hevm do not agree. hevm has
-- the last word about failures, and each such sequence is a mistake in one of
-- the engines: it goes to the folder @unconfirmed@ in the corpus folder, with a
-- note that says where they part.
module Echidna.Unconfirmed
  ( End
  , Run(..)
  , Dispute(..)
  , runInHevm
  , askHevm
  , whereTheyPart
  , keep
  , keepFirst
  ) where

import Control.Exception (IOException, handle, try)
import Control.Monad (unless, when)
import Control.Monad.Reader (ReaderT, runReaderT)
import Data.Aeson (encode, encodeFile)
import Data.Bifunctor (first)
import Data.ByteString.Char8 qualified as BS8
import Data.ByteString.Lazy qualified as LBS
import Data.Hashable (hash)
import Data.IORef (atomicModifyIORef')
import Data.List (zip4)
import Data.Maybe (listToMaybe)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)
import Data.Version (showVersion)
import Paths_echidna (version)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), (<.>))
import System.IO (stderr)
import UnliftIO.Exception (tryAny)

import EVM.Types (FrameState(..), Memory(..), VM(..), VMResult, VMType(Concrete))

import Echidna.Evm2 (callName, countNote, noteCause, sameOutcome)
import Echidna.Exec (execTxOrThrow)
import Echidna.Minimize.Replay (execFast, newQueriesWithFFI, privateEnv)
import Echidna.Onchain (showError)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Engine (engineName)
import Echidna.Types.Evm2 (Evm2(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Tx (Tx)
import Echidna.Types.Worker (CampaignEvent(ServerLog))
import Echidna.Worker (pushCampaignEvent)

-- | How a call ended, and the state after it
type End = (VMResult Concrete, VM Concrete)

-- | A sequence in one engine
data Run = Run
  { ends :: [End]
  , stop :: Maybe (Int, Tx, String)
    -- ^ The call at which the engine stopped with an error, if it did
  }

-- | A sequence on which the engines do not agree
data Dispute = Dispute
  { cause :: String   -- ^ The first line of the note
  , says  :: [String] -- ^ What each engine says about it
  , vm0   :: VM Concrete -- ^ Before the sequence
  , txs   :: [Tx]
  , hevm  :: Run
  , fast  :: Maybe Run -- ^ The run in evm2; without it, evm2 runs the sequence again
  }

runInHevm :: Env -> VM Concrete -> [Tx] -> IO Run
runInHevm env vm txs = do
  private <- privateEnv env
  runWith env (\v tx -> runReaderT (execTxOrThrow v tx) private) vm txs

runWith :: Env -> (VM Concrete -> Tx -> IO End) -> VM Concrete -> [Tx] -> IO Run
runWith env run = go 1
  where
  go _ _ [] = pure $ Run [] Nothing
  go n vm (tx : rest) = tryAny (run vm tx) >>= \case
    Left e -> pure $ Run [] (Just (n, tx, take 1000 (showError env e)))
    Right (result, after) -> do
      let !end = withoutMemory after
      later <- go (n + 1) end rest
      pure later { ends = (result, end) : later.ends }
  -- all states of the sequence are kept, and the memory of a call can be big
  withoutMemory vm = let !state = vm.state { stack = [], memory = SymbolicMemory mempty } in vm { state }

-- | Run a sequence in hevm, and then ask it something about the state it ends
-- in. 'Left' says where hevm stopped with an error, if it did.
askHevm :: Env -> VM Concrete -> [Tx] -> (VM Concrete -> ReaderT Env IO a) -> IO (Run, Either String a)
askHevm env vm txs question = do
  run <- runInHevm env vm txs
  answer <- case run.stop of
    Just (n, tx, why) -> pure $ Left $ "stopped at call " <> show n <> ", " <> callName tx <> ": " <> why
    Nothing -> first (\e -> "stopped in the check after the last call: " <> take 1000 (showError env e))
      <$> tryAny (runReaderT (question $ last $ vm : map snd run.ends) env)
  pure (run, answer)

-- | The first call that ends differently in evm2 and in hevm, and what differs.
whereTheyPart :: [Tx] -> Run -> Run -> Maybe (Int, Tx, [String])
whereTheyPart txs evm2 hevm = listToMaybe $
  [ (n, tx, differences) | (n, tx, a, b) <- zip4 [1 ..] txs evm2.ends hevm.ends
                         , let differences = sameOutcome a b, not (null differences) ]
  <> [ (n, tx, [name <> " stopped: " <> why]) | (name, run) <- [("hevm", hevm), ("evm2", evm2)], Just (n, tx, why) <- [run.stop] ]

-- | 'keep' for something that hevm did not confirm. A failure that stays is
-- found again after every later call of the sequence: only the first time is
-- written, the others are counted. If the engines say something else about it
-- later, that is another disagreement.
keepFirst :: Env -> Evm2 -> Dispute -> IO ()
keepFirst env evm2 d = do
  noteCause evm2 d.cause
  new <- atomicModifyIORef' evm2.disputed $ \seen -> (Set.insert (d.cause, d.says) seen, (d.cause, d.says) `Set.notMember` seen)
  when new $ keep env evm2 d

-- | Write a sequence in the corpus format, and a note with the same name. The
-- same sequence with the same cause is written once. A test that fails before
-- any call has only the note. If there is no corpus folder, or it cannot be
-- written, both go to the log.
keep :: Env -> Evm2 -> Dispute -> IO ()
keep env evm2 d = case env.cfg.campaignConf.corpusDir of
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
      text <- note $ if null d.txs
        then "There is no file with calls: the test fails in the state after the deployment. To see it again, run with engine: compare"
        else "To see it again: copy " <> name <> ".txt to the folder coverage of an empty corpus folder, and run with that and engine: compare"
      written <- try $ do
        createDirectoryIfMissing True folder
        unless (null d.txs) $ encodeFile file d.txs
        -- last, because it says that the sequence is there
        BS8.writeFile noteFile text
      case written of
        Left (e :: IOException) -> printed (show e)
        Right () -> do
          _ <- countNote evm2 $ "evm2: sequences on which the engines differ, kept in " <> folder
          pushCampaignEvent env $ ServerLog $ "evm2: " <> d.cause <> ", kept: " <> (if null d.txs then noteFile else file)
  where
  ident = hash (d.cause, d.txs)
  note end = do
    fast <- maybe runAgain pure d.fast
    let conf = env.cfg.campaignConf
        settings = "engine: " <> T.unpack (engineName conf.engine) <> ", engineCheck: " <> show conf.engineCheck
          <> ", testMode: " <> env.cfg.solConf.testMode <> ", allowFFI: " <> show env.cfg.solConf.allowFFI
          <> ", rpcBlock: " <> maybe "none" show env.cfg.rpcBlock
        firstCall = case whereTheyPart d.txs fast d.hevm of
          Just (n, tx, differences) ->
            ("first call that ends differently: call " <> show n <> ", " <> callName tx <> " (evm2 / hevm)")
              : map ("  " <>) (take 20 differences)
          Nothing -> ["no call ends differently: only the check of the test does, or evm2 when it ran the sequence the first time"]
    pure $ encodeUtf8 $ T.pack $ unlines $
      [d.cause, "", show (length d.txs) <> " calls"] <> d.says <> firstCall <> ["", settings, "Echidna " <> showVersion version, end]
  runAgain = do
    private <- privateEnv env
    queries <- newQueriesWithFFI
    runWith env (execFast (Just evm2) private queries) d.vm0 d.txs
  printed why = do
    n <- countNote evm2 "evm2: sequences on which the engines differ, printed above, not kept in a folder"
    text <- note "The sequence, in the format of the corpus:"
    -- In one piece, so that lines of other workers do not get into it. The log
    -- can be on the same full disk, and that must not end the worker.
    handle (\(_ :: IOException) -> pure ()) $ BS8.hPutStr stderr $ (if n == 1 then "evm2: sequences on which the engines differ are printed here: " <> encodeUtf8 (T.pack why) <> "\n" else "")
      <> text <> LBS.toStrict (encode d.txs) <> "\n\n"
