module Echidna.Output.Corpus where

import Control.Exception (IOException, handle)
import Control.Monad (filterM, unless)
import Control.Monad.Extra (unlessM)
import Data.Aeson (ToJSON(..), decodeStrict, encodeFile)
import Data.ByteString qualified as BS
import Data.Hashable (hash)
import Data.Maybe (catMaybes)
import Data.Time (LocalTime)
import System.Directory (createDirectoryIfMissing, doesFileExist, makeAbsolute, makeRelativeToCurrentDirectory)
import System.FilePath ((</>), (<.>))

import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Test (EchidnaTest(..))
import Echidna.Types.Tx (Tx)
import Echidna.Types.Worker
import Echidna.Utility (listDirectory)
import Echidna.Worker (pushCampaignEvent)

saveTxs :: Env -> FilePath -> [[Tx]] -> IO ()
saveTxs env dir = mapM_ saveTxSeq where
  saveTxSeq txSeq = do
    createDirectoryIfMissing True dir
    let file = dir </> (show . abs . hash) txSeq <.> "txt"
    unlessM (doesFileExist file) $ do
      encodeFile file (toJSON txSeq)
      pushCampaignEvent env (ReproducerSaved file)

loadTxs :: FilePath -> IO [(FilePath, [Tx])]
loadTxs dir = do
  files <- findTxs dir
  txSeqs <- catMaybes <$> mapM (\(file, readTxs) -> fmap (file,) <$> readTxs) files
  putStrLn ("Loaded " ++ show (length txSeqs) ++ " transaction sequences from " ++ dir)
  pure txSeqs

-- | The sequences of a folder, each read from its file only when it is needed:
-- decoded, a big corpus takes more memory than the campaign itself.
-- 'Nothing' if the file does not hold a sequence, or is gone by then.
findTxs :: FilePath -> IO [(FilePath, IO (Maybe [Tx]))]
findTxs dir = do
  createDirectoryIfMissing True dir
  folder <- makeAbsolute dir
  files <- filterM (doesFileExist . (folder </>)) =<< mapM makeRelativeToCurrentDirectory =<< listDirectory dir
  pure [ (file, readTxs (folder </> file)) | file <- files ]
  where
  readTxs path = handle (\(_ :: IOException) -> pure Nothing) $ decodeStrict <$> BS.readFile path

-- Save corpus/reproducers transactions based on an event
saveCorpusEvent :: Env -> (LocalTime, CampaignEvent) -> IO ()
saveCorpusEvent env (_time, campaignEvent) = do
  case env.cfg.campaignConf.corpusDir of
    Just corpusDir -> saveEvent corpusDir campaignEvent
    Nothing -> pure ()
  where
    saveEvent dir (WorkerEvent _workerId _workerType event) =
      maybe (pure ()) (saveFile dir) $ getEventInfo event
    saveEvent _ _ = pure ()

    getEventInfo = \case
      -- TODO: We save intermediate reproducers in separate directories.
      -- This is because there can be a lot of them and we want to skip
      -- loading those on startup. Ideally, we should override the same file
      -- with a better version of a reproducer, this is smaller or more optimized.
      TestFalsified test -> Just ("reproducers-unshrunk", test.reproducer)
      TestOptimized test -> Just ("reproducers-optimizations", test.reproducer)
      NewCoverage { transactions } -> Just ("coverage", transactions)
      _ -> Nothing

    saveFile dir (subdir, txs) =
      unless (null txs) $
        handle exceptionHandler $ saveTxs env (dir </> subdir) [txs]

    exceptionHandler (e :: IOException) =
      pushCampaignEvent env (Failure $ "Problem while writing to file: " ++ show e)
