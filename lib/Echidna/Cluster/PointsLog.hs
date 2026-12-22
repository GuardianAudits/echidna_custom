-- | A record of when a shard covered which points, in the same form for
-- isolated and for connected shards. The union over the shards of a run at a
-- given time can be read from these files, but from nothing else.
module Echidna.Cluster.PointsLog
  ( withPointsLog
  , pointsLogName
  ) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_, unless)
import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.Types (Pair)
import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)
import GHC.Clock (getMonotonicTime)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import UnliftIO.Async (withAsync)
import UnliftIO.Exception (finally, tryAny)

import Echidna.Cluster.Points (markKnown, missingPoints, newKnownPoints)
import Echidna.Cluster.Protocol (PointSet(..))
import Echidna.Types.Cluster (AttributedPoints(..))
import Echidna.Types.Config (Env)
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.Worker (pushCampaignEvent)

pointsLogName :: FilePath
pointsLogName = "points.jsonl"

-- | Append to the log in this directory while the campaign runs: the new
-- points once per interval (in seconds) and at the end, and what the given
-- action hands over. A shard that starts again goes on in the same file.
withPointsLog :: Env -> FilePath -> Double -> IO [AttributedPoints] -> IO a -> IO a
withPointsLog env dir interval takeFinds campaign = do
  -- the coverage of the deployment is known from the start
  known <- newKnownPoints env
  begin <- getMonotonicTime
  let
    path = dir </> pointsLogName
    write = LBS.appendFile path . (<> "\n") . encode
    points = do
      at <- getPOSIXTime
      new <- Set.fromList <$> missingPoints env known
      unless (Set.null new) $ do
        write $ record "points" at ["points" .= PointSet new]
        -- only then, so that a failed write is made up for
        markKnown env known new
    finds = takeFinds >>= mapM_ (\f -> write $ record "find" (realToFrac f.at)
      ["import" .= f.imported, "prefix" .= f.prefix, "index" .= f.index, "points" .= PointSet f.points])
    loop n = do
      threadDelay 1000000
      complain finds
      now <- getMonotonicTime
      if now >= begin + n * interval
        then complain points >> loop (fromIntegral (floor ((now - begin) / interval) + 1 :: Int))
        else loop n
  complain $ do
    createDirectoryIfMissing True dir
    getPOSIXTime >>= \at -> write (record "start" at [])
  withAsync (loop 1) (const campaign) `finally` forM_ [finds, points] complain
  where
  record :: Text -> POSIXTime -> [Pair] -> Value
  record kind at fields = object $ ["type" .= kind, "at" .= at] <> fields
  complain action = tryAny action >>= \case
    Left e -> pushCampaignEvent env $ Failure $ "cannot write the log of covered points: " <> show e
    Right () -> pure ()
