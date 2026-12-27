{-# LANGUAGE TupleSections #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TemplateHaskell #-}

module Echidna.Output.Source where

import Control.Monad (unless)
import Control.Monad.ST (runST)
import Data.Aeson (ToJSON(..), object, (.=))
import Data.Bits ((.|.))
import Data.ByteString qualified as BS
import Data.Foldable
import Data.List (intercalate, nub, sort, sortOn)
import Data.List.NonEmpty qualified as NE
import Data.Map (Map)
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.Map qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, catMaybes)
import Data.Sequence qualified as Seq
import Data.Set qualified as S
import Data.Text (Text, pack)
import Data.Text qualified as T
import Data.Text.IO (writeFile)
import Data.Time (getCurrentTime, formatTime, defaultTimeLocale)
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Vector.Unboxed.Mutable qualified as VUM
import Data.Word (Word64)
import HTMLEntities.Text qualified as HTML
import Prelude hiding (writeFile)
import System.Directory (createDirectoryIfMissing, removeFile)
import System.FilePath ((</>), splitDirectories, joinPath, takeDirectory)
import System.FilePath.Glob qualified as Glob
import Text.Mustache (substituteValue, toMustache)
import Text.Mustache.Compile (embedTemplate)
import Language.Haskell.TH.Syntax (addDependentFile)
import Text.Mustache.Types (Template, Value(..))
import Text.Printf (printf)

import EVM.Dapp (DappInfo(..))
import EVM.Solidity (CodeType(..), SourceCache(..), SrcMap, SolcContract(..))
import EVM.Solidity qualified as Solidity (SrcMap(..))
import EVM.Types (W256)

import Echidna.Encoding (decodeUtf8OrEscaped)
import Echidna.SourceAnalysis.Slither (AssertLocation(..), assertLocationList, SlitherInfo(..))
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (Env(..), EConfig(..), RunnableLines)
import Echidna.Coverage.HitCounts (HitCountSnapshot(..), snapshotHitCounts)
import Echidna.Types.Coverage
  (CoverageInfo, FrozenCoverageMap, OpIx, TxResults, unpackTxResults, CoverageFileType (..), mergeCoverageMaps, snapshotUnits)
import Echidna.Types.Tx (TxResult(..))
import Echidna.Utility (ifItFits)

-- | Embedded template with partials for coverage reports. The templates are
-- registered as dependencies so editing them recompiles this module; the
-- embedding alone does not.
coverageTemplate :: Template
coverageTemplate = $(do
  mapM_ addDependentFile
    [ "lib/Echidna/Output/assets/coverage.mustache"
    , "lib/Echidna/Output/assets/styles.mustache"
    , "lib/Echidna/Output/assets/scripts.mustache" ]
  embedTemplate ["lib/Echidna/Output/assets"] "coverage.mustache")

-- | Filter files based on exclude patterns, using relative paths from common prefix
filterExcludedFiles :: [Text] -> FilePath -> [(FilePath, V.Vector Text)] -> [(FilePath, V.Vector Text)]
filterExcludedFiles excludePatterns commonPrefix allFiles =
  let patterns = map (Glob.compile . T.unpack) excludePatterns
      isExcluded filePath =
        let relativePath = makeRelativePath commonPrefix filePath
        in any (`Glob.match` relativePath) patterns
  in filter (not . isExcluded . fst) allFiles

saveCoverages
  :: Env
  -> Int
  -> FilePath
  -> SourceCache
  -> RunnableLines
  -> [SolcContract]
  -> IO ()
saveCoverages env seed d sc runnable cs = do
  let fileTypes = env.cfg.campaignConf.coverageFormats
      coverageExcludes = env.cfg.campaignConf.coverageExcludes
      projectName = env.cfg.projectName
  snapshot <- snapshotCoverage env
  mapM_ (\ty -> saveCoverage ty seed d sc runnable cs snapshot projectName coverageExcludes) fileTypes

saveCoverage
  :: CoverageFileType
  -> Int
  -> FilePath
  -> SourceCache
  -> RunnableLines
  -> [SolcContract]
  -> CoverageSnapshot
  -> Maybe Text
  -> [Text]
  -> IO ()
saveCoverage fileType seed d sc runnable cs snapshot projectName excludePatterns = do
  let extension = coverageFileExtension fileType
      fn = d </> "covered." <> show seed <> extension
  currentTime <- getCurrentTime
  let timestamp = T.pack $ formatTime defaultTimeLocale "%B %d, %Y at %H:%M:%S UTC" currentTime
      cc = ppCoveredCode fileType sc runnable cs snapshot projectName timestamp excludePatterns
  createDirectoryIfMissing True d
  ifItFits fn (writeFile fn cc) (removeFile fn)

coverageFileExtension :: CoverageFileType -> String
coverageFileExtension Lcov = ".lcov"
coverageFileExtension Html = ".html"
coverageFileExtension Txt = ".txt"

-- | Save only LCOV coverage triggered by HTTP hook, with timestamp in filename
saveLcovHook
  :: Env
  -> FilePath
  -> SourceCache
  -> [SolcContract]
  -> IO FilePath
saveLcovHook env d sc cs = do
  snapshot <- snapshotCoverage env
  currentTime <- getCurrentTime
  let timestamp = formatTime defaultTimeLocale "%Y%m%d_%H%M%S" currentTime
      fn = d </> "hook_" <> timestamp <> ".lcov"
      excludePatterns = env.cfg.campaignConf.coverageExcludes
      cc = ppCoveredCode Lcov sc env.runnableLines cs snapshot Nothing (T.pack timestamp) excludePatterns
  createDirectoryIfMissing True d
  writeFile fn cc
  pure fn

-- | Everything a coverage report is rendered from.
--
-- Guardian Sentry reads the LCOV and text reports and the line hits
-- ('coverageLineHits'), so those keep being computed from 'merged' exactly as
-- before hit counts existed. Execution counts reach only the HTML report and
-- the separate 'coverageLineExecutions' outputs, computed from 'units' and
-- 'hits'.
data CoverageSnapshot = CoverageSnapshot
  { merged :: FrozenCoverageMap
    -- ^ per contract, creation code merged into runtime ('mergeCoverageMaps')
  , units :: UnitCoverage
  , hits :: Maybe HitCounts
    -- ^ only when the campaign kept hit counts
  }

snapshotCoverage :: Env -> IO CoverageSnapshot
snapshotCoverage env = do
  merged <- mergeCoverageMaps env.dapp env.coverageRefInit env.coverageRefRuntime
  units <- snapshotUnits env.coverageRefInit env.coverageRefRuntime
  hits <- if env.hitCountBudget > 0 then Just <$> snapshotHitCounts env.coverageSlots else pure Nothing
  pure CoverageSnapshot { merged, units, hits }

-- | Per-pc coverage of every code unit, keyed by unit.
type UnitCoverage = Map (CodeType, W256) (VU.Vector CoverageInfo)

-- | Committed hit counts of every code unit, keyed by unit.
type HitCounts = Map (CodeType, W256) HitCountSnapshot

-- | Pretty-print the covered code
ppCoveredCode :: CoverageFileType -> SourceCache -> RunnableLines -> [SolcContract] -> CoverageSnapshot -> Maybe Text -> Text -> [Text] -> Text
ppCoveredCode fileType sc runtimeLinesMap cs snapshot projectName timestamp excludePatterns
  | null snapshot.merged = "Coverage map is empty"
  | Html <- fileType = htmlTemplate filteredFiles runtimeLinesMap covLines showCounts projectName timestamp commonPrefix
  | otherwise = let
    -- Pretty print individual file coverage
    ppFile (srcPath, srcLines) =
      let runtimeLines = fromMaybe mempty $ Map.lookup srcPath runtimeLinesMap
          marked = markLines fileType srcLines runtimeLines (fromMaybe Map.empty (Map.lookup srcPath resultLines))
      in T.unlines (changeFileName srcPath : changeFileLines (V.toList marked))
    -- Text to add to top of the file
    topHeader = case fileType of
      Lcov -> "TN:\n"
      Txt  -> ""
    -- Alter file name
    changeFileName (T.pack -> fn) = case fileType of
      Lcov -> "SF:" <> fn
      Txt  -> fn
    -- Alter file contents
    changeFileLines ls = case fileType of
      Lcov -> ls ++ ["end_of_record"]
      Txt  -> ls
    in topHeader <> T.unlines (map ppFile filteredFiles)
  where
    -- Count cells appear in the HTML report when the campaign kept hit counts
    showCounts = isJust snapshot.hits
    -- Covered lines with hit counts, for the HTML report
    covLines = srcMapCov sc snapshot.units snapshot.hits cs
    -- Covered lines with their results, for the text and LCOV reports
    resultLines = srcMapResults sc snapshot.merged cs
    -- Collect all the possible lines from all the files
    allFiles = decodedSourceFiles sc
    -- Find common path prefix for filtering
    commonPrefix = findCommonPathPrefix (map fst allFiles)
    -- Filter out excluded files using relative paths
    filteredFiles = filterExcludedFiles excludePatterns commonPrefix allFiles

-- | Mark one particular line, from a list of lines, keeping the order of them.
-- Guardian Sentry reads the text and LCOV formats, so they are rendered from
-- 'srcMapResults' exactly as before hit counts existed.
markLines :: CoverageFileType -> V.Vector Text -> S.Set Int -> Map Int [TxResult] -> V.Vector Text
markLines fileType codeLines runtimeLines resultMap =
  V.map markLine . V.filter shouldUseLine $ V.indexed codeLines
  where
  shouldUseLine (i, _) = case fileType of
    Lcov -> (i + 1) `S.member` runtimeLines
    _ -> True
  markLine (i, codeLine) =
    let n = i + 1
        results  = fromMaybe [] (Map.lookup n resultMap)
        markers = sort $ nub $ getMarker <$> results
        wrapLine :: Text -> Text
        wrapLine line = case fileType of
          Html -> "<span class='" <> cssClass <> "'>" <>
                        HTML.text line <>
                     "</span>"
          _ -> line
          where
          cssClass = if n `S.member` runtimeLines then getCSSClass markers else "n" -- fallback to 'neutral' class.
        result = case fileType of
          Lcov -> pack $ printf "DA:%d,%d" n (length results)
          _ -> pack $ printf " %-4s %s" markers (wrapLine codeLine)

    in result

getCSSClass :: String -> Text
getCSSClass markers =
  case markers of
   []                      -> "u" -- unexecuted
   _  | '*' `elem` markers -> "e" -- executed
   _                       -> "r" -- reverted

-- | Select the proper marker, according to the result of the transaction
getMarker :: TxResult -> Char
getMarker ReturnTrue    = '*'
getMarker ReturnFalse   = '*'
getMarker Stop          = '*'
getMarker ErrorRevert   = 'r'
getMarker ErrorOutOfGas = 'o'
getMarker _             = 'e'

-- | Coverage of one source line.
data LineCoverage = LineCoverage
  { results :: TxResults
    -- ^ transaction results observed with this line's instructions last
  , counts :: Maybe Counts
    -- ^ execution counts; 'Nothing' when unknown, because a unit mapping to
    -- this line keeps no counts (too large, over budget, or dropped)
  }

data Counts = Counts
  { execs :: Int
    -- ^ executions of the line's instructions inside completed transactions
  , failedExecs :: Int
    -- ^ those inside transactions that did not succeed
  }

-- | Merge across distinct code units: results accumulate, counts add up, and
-- an unknown count is absorbing.
instance Semigroup LineCoverage where
  a <> b = LineCoverage (a.results .|. b.results) (liftA2 addCounts a.counts b.counts)
    where addCounts x y = Counts (x.execs + y.execs) (x.failedExecs + y.failedExecs)

-- | Merge within one code unit, where several instructions (and several
-- owning contracts' source maps) land on the same line: the line ran as often
-- as its most-executed instruction, never the sum.
maxLine :: LineCoverage -> LineCoverage -> LineCoverage
maxLine a b = LineCoverage (a.results .|. b.results) (liftA2 maxCounts a.counts b.counts)
  where maxCounts x y = Counts (max x.execs y.execs) (max x.failedExecs y.failedExecs)

type LineMap = Map FilePath (Map Int LineCoverage)

-- | Source lines covered, with hit counts when available. Code units are the
-- runtime and creation code of every contract, each processed once even when
-- several contracts share it; a shared unit is attributed to each owner's
-- source map with the within-unit merge, and only distinct units are summed.
srcMapCov :: SourceCache -> UnitCoverage -> Maybe HitCounts -> [SolcContract] -> LineMap
srcMapCov sc units hits contracts =
  Map.unionsWith (Map.unionWith (<>)) [unitLines unit owners | (unit, owners) <- Map.toList unitOwners]
  where
  position = positionIn sc

  unitOwners :: Map (CodeType, W256) [SolcContract]
  unitOwners = Map.fromListWith (++) $ concat
    [ [((Runtime, c.runtimeCodehash), [c]), ((Creation, c.creationCodehash), [c])] | c <- contracts ]

  unitLines unit@(kind, _) owners = case Map.lookup unit units of
    Nothing -> mempty
    Just vec -> Map.unionsWith (Map.unionWith maxLine)
      [ linesOf c kind vec (countsAt unit) | c <- sortOn (.contractName) owners ]

  -- Per-pc counts of a unit, if the campaign kept them for it
  countsAt unit = case hits >>= Map.lookup unit of
    Just snap | not snap.incomplete -> \pc -> Just (Counts (snap.execs VU.! pc) (snap.failedExecs VU.! pc))
    _ -> const Nothing

  linesOf :: SolcContract -> CodeType -> VU.Vector CoverageInfo -> (Int -> Maybe Counts) -> LineMap
  linesOf c kind vec countAt = byPath (Map.unionWith maxLine) sc $ VU.ifoldl' step mempty vec
    where
    -- creation-code op indices follow the runtime source map (see srcMapForOpLocation)
    offset = case kind of
      Runtime -> 0
      Creation -> length c.runtimeSrcmap
    step acc pc (opIx, _stackDepths, txResults)
      | opIx == -1 = acc -- not covered
      | otherwise = case srcMapForOpLocation c (opIx + offset) >>= position of
          Just (file, line) ->
            IntMap.insertWith (Map.unionWith maxLine) file
              (Map.singleton line (LineCoverage txResults (countAt pc))) acc
          Nothing -> acc

-- | Per-line hits of every active line, for MCP coverage polling and
-- @coverage_hits.json@: the same value as LCOV's @DA:@ record.
coverageLineHits
  :: SourceCache
  -> RunnableLines
  -> FrozenCoverageMap
  -> [SolcContract]
  -> [Text]
  -> Map FilePath (Map Int Word64)
coverageLineHits sc runnable merged contracts =
  activeLineReport sc runnable (srcMapResults sc merged contracts) (maybe 0 (fromIntegral . length))

-- | Executions of one line, as @coverage_exec_counts.json@ and the MCP
-- executions feed report them. Both are 'Nothing' (JSON @null@) when the
-- count is unknown: the campaign kept no hit counts, or a code unit mapping to
-- the line keeps none.
data LineExecutions = LineExecutions
  { executions :: Maybe Int
    -- ^ executions inside completed transactions
  , failed :: Maybe Int
    -- ^ those inside transactions that did not succeed
  } deriving (Eq, Show)

instance ToJSON LineExecutions where
  toJSON l = object ["executions" .= l.executions, "failed" .= l.failed]

-- | Per-line execution counts of every active line, keyed like
-- 'coverageLineHits'. A line that never ran has zero executions.
coverageLineExecutions
  :: SourceCache
  -> RunnableLines
  -> UnitCoverage
  -> Maybe HitCounts
  -> [SolcContract]
  -> [Text]
  -> Map FilePath (Map Int LineExecutions)
coverageLineExecutions sc runnable units hits contracts =
  activeLineReport sc runnable (srcMapCov sc units hits contracts) lineExecutions
  where
    lineExecutions covered = case (hits, covered) of
      (Nothing, _) -> LineExecutions Nothing Nothing
      (Just _, Nothing) -> LineExecutions (Just 0) (Just 0)
      (Just _, Just lc) -> LineExecutions ((.execs) <$> lc.counts) ((.failedExecs) <$> lc.counts)

-- | One value per active line of every file not excluded, keyed by the path
-- relative to the sources' common prefix.
activeLineReport
  :: SourceCache
  -> RunnableLines
  -> Map FilePath (Map Int b)
  -> (Maybe b -> a)
  -> [Text]
  -> Map FilePath (Map Int a)
activeLineReport sc runtimeLinesMap covLines valueOf excludePatterns =
  let
    allFiles = decodedSourceFiles sc
    commonPrefix = findCommonPathPrefix (map fst allFiles)
    filteredFiles = filterExcludedFiles excludePatterns commonPrefix allFiles
    fileLines srcPath =
      let runtimeLines = fromMaybe mempty $ Map.lookup srcPath runtimeLinesMap
          covered = fromMaybe Map.empty (Map.lookup srcPath covLines)
      in ( makeRelativePath commonPrefix srcPath
         , Map.fromList [ (line, valueOf (Map.lookup line covered)) | line <- S.toList runtimeLines ] )
  in Map.fromList (map (fileLines . fst) filteredFiles)

decodedSourceFiles :: SourceCache -> [(FilePath, V.Vector Text)]
decodedSourceFiles sc =
  (\(path, src) -> (path, V.fromList (decodeUtf8OrEscaped <$> BS.split 0xa src))) <$> Map.elems sc.files

-- | The results seen on each covered line, as the text and LCOV reports and
-- 'coverageLineHits' have always computed them: per contract, from its merged
-- runtime and creation coverage, appending every instruction's results, and
-- across contracts the first contract to cover a line wins. Kept as is
-- because Guardian Sentry reads those values; 'srcMapCov' is the unit-based
-- view that carries hit counts.
srcMapResults :: SourceCache -> FrozenCoverageMap -> [SolcContract] -> Map FilePath (Map Int [TxResult])
srcMapResults sc covMap contracts =
  Map.unionsWith Map.union $ linesCovered <$> contracts
  where
  position = positionIn sc

  linesCovered :: SolcContract -> Map FilePath (Map Int [TxResult])
  linesCovered c = byPath (Map.unionWith (<>)) sc $
    case Map.lookup c.runtimeCodehash covMap of
      Just vec -> VU.foldl' (\acc covInfo -> case covInfo of
        (-1, _, _) -> acc -- not covered
        (opIx, _stackDepths, txResults) ->
          case srcMapForOpLocation c opIx of
            Just srcMap ->
              case position srcMap of
                Just (file, line) ->
                  IntMap.alter
                    (Just . innerUpdate . fromMaybe mempty)
                    file
                    acc
                  where
                  innerUpdate =
                    Map.alter
                      -- in front, as the lists get long; nobody reads their order
                      (Just . (unpackTxResults txResults <>) . fromMaybe mempty)
                      line
                Nothing -> acc
            Nothing -> acc
        ) mempty vec
      Nothing -> mempty

-- | Given a contract, and tuple as coverage, return the corresponding mapped line (if any)
srcMapForOpLocation :: SolcContract -> OpIx -> Maybe SrcMap
srcMapForOpLocation contract opIx
  | opIx < runtimeOps = Seq.lookup opIx contract.runtimeSrcmap
  | otherwise = Seq.lookup (opIx - runtimeOps) contract.creationSrcmap
  where runtimeOps = Seq.length contract.runtimeSrcmap

-- | File number and line of a source location, the line as hevm's
-- 'srcMapCodePos' has it. That one counts the lines from the start of the file
-- each time. Here each file is searched for its line breaks once: keep the
-- partially applied function for all locations.
positionIn :: SourceCache -> SrcMap -> Maybe (Int, Int)
positionIn sc = \sm -> do
  breaks <- IntMap.lookup sm.file files
  pure (sm.file, before sm.offset breaks 0 (VU.length breaks) + 1)
  where
  files = IntMap.fromList [ (file, VU.fromList (BS.elemIndices 0xa src)) | (file, (_, src)) <- Map.toList sc.files ]
  -- how many line breaks lie before the offset
  before :: Int -> VU.Vector Int -> Int -> Int -> Int
  before offset breaks lo hi
    | lo >= hi = lo
    | breaks VU.! mid < offset = before offset breaks (mid + 1) hi
    | otherwise = before offset breaks lo mid
    where mid = (lo + hi) `div` 2

-- | From file numbers to paths. Only at the end: a big suite has millions of
-- source locations, and comparing its long paths for each took minutes.
byPath :: (a -> a -> a) -> SourceCache -> IntMap a -> Map FilePath a
byPath merge sc files = Map.fromListWith merge
  [ (path, a) | (file, a) <- IntMap.toList files, Just (path, _) <- [Map.lookup file sc.files] ]

-- | The lines of each file that can be executed, so without comments and blank
-- lines. A big suite has so many source locations that this takes seconds: for
-- the campaign's own contracts use 'runnableLines' of the 'Env'.
buildRunnableLines :: SourceCache -> [SolcContract] -> RunnableLines
buildRunnableLines sc contracts = Map.filter (not . S.null) $ Map.fromListWith (<>)
  [ (path, linesAt src seen) | (file, (path, src)) <- Map.toList sc.files, Just seen <- [IntMap.lookup file marked] ]
  where
  -- per file, which offsets some instruction points to
  marked :: IntMap (VU.Vector Bool)
  marked = runST $ do
    marks <- IntMap.fromList <$> sequence
      [ (file,) <$> VUM.replicate (BS.length src + 1) False | (file, (_, src)) <- Map.toList sc.files ]
    let mark sm = forM_ (IntMap.lookup sm.file marks) $ \seen ->
          VUM.write seen (max 0 (min sm.offset (VUM.length seen - 1))) True
    forM_ contracts $ \c -> mapM_ mark c.runtimeSrcmap >> mapM_ mark c.creationSrcmap
    traverse VU.unsafeFreeze marks

  linesAt src seen = S.fromList
    [ line | (line, start, end) <- zip3 [1..] (0 : map (+ 1) breaks) (breaks <> [BS.length src])
           , VU.or (VU.slice start (end - start + 1) seen) ]
    where breaks = BS.elemIndices 0xa src

-- | Check that all assertions were hit, and log a warning if they weren't
checkAssertionsCoverage
  :: SourceCache
  -> Env
  -> IO ()
checkAssertionsCoverage sc env = do
  covMap <- mergeCoverageMaps env.dapp env.coverageRefInit env.coverageRefRuntime
  let
    cs = Map.elems env.dapp.solcByName
    asserts = maybe [] (concatMap assertLocationList . Map.elems . (.asserts)) env.slitherInfo
    covLines = srcMapResults sc covMap cs
  mapM_ (checkAssertionReached covLines) asserts

-- | Helper function for `checkAssertionsCoverage` which checks a single assertion
-- and logs a warning if it wasn't hit
checkAssertionReached :: Map String (Map Int [TxResult]) -> AssertLocation -> IO ()
checkAssertionReached covLines assert =
  maybe
    warnAssertNotReached checkCoverage
    (Map.lookup assert.filenameAbsolute covLines)
  where
   checkCoverage coverage = let lineNumbers = Map.keys coverage in
     unless (NE.head assert.assertLines `elem` lineNumbers) warnAssertNotReached
   warnAssertNotReached =
    putStrLn $ "WARNING: assertion at file: " ++ assert.filenameRelative
       ++ " starting at line: " ++ show (NE.head assert.assertLines) ++ " was never reached"

-- | Find the common path prefix among all file paths
findCommonPathPrefix :: [FilePath] -> FilePath
findCommonPathPrefix [] = ""
findCommonPathPrefix [path] = takeDirectory path
findCommonPathPrefix paths =
  let pathComponents = map splitDirectories paths
      commonComponents = foldl1 commonPrefix pathComponents
  in joinPath commonComponents
  where
    commonPrefix [] _ = []
    commonPrefix _ [] = []
    commonPrefix (x:xs) (y:ys)
      | x == y = x : commonPrefix xs ys
      | otherwise = []

-- | Convert absolute path to relative path given a base directory
makeRelativePath :: FilePath -> FilePath -> FilePath
makeRelativePath basePath filePath =
  let baseComponents = splitDirectories basePath
      fileComponents = splitDirectories filePath
  in maybe filePath joinPath (stripPrefix baseComponents fileComponents)
  where
    stripPrefix [] ys = Just ys
    stripPrefix _ [] = Nothing
    stripPrefix (x:xs) (y:ys)
      | x == y = stripPrefix xs ys
      | otherwise = Nothing

-- | Generate modern HTML coverage report using mustache template
htmlTemplate :: [(FilePath, V.Vector Text)] -> Map FilePath (S.Set Int) -> LineMap -> Bool -> Maybe Text -> Text -> FilePath -> Text
htmlTemplate allFiles runtimeLinesMap covLines showCounts projectName timestamp commonPrefix =
  substituteValue coverageTemplate $ buildTemplateContext allFiles runtimeLinesMap covLines showCounts projectName timestamp commonPrefix

-- | Build the context object for the mustache template
buildTemplateContext :: [(FilePath, V.Vector Text)] -> Map FilePath (S.Set Int) -> LineMap -> Bool -> Maybe Text -> Text -> FilePath -> Value
buildTemplateContext allFiles runtimeLinesMap covLines showCounts projectName timestamp commonPrefix =
  let
    totalFiles = length allFiles
    (totalLines, totalCoveredLines, totalActiveLines) = calculateTotalStats allFiles runtimeLinesMap covLines
    coveragePercentage = if totalActiveLines == 0 then 0 else (totalCoveredLines * 100) `div` totalActiveLines

    -- Build title with optional project name
    title = case projectName of
      Just name -> "Echidna Coverage Report - " <> name
      Nothing -> "Echidna Coverage Report"

    filesData = map (buildFileContext runtimeLinesMap covLines commonPrefix) allFiles
  in toMustache $ (Map.fromList :: [(Text, Value)] -> Map Text Value)
    [ ("title", toMustache title)
    , ("totalFiles", toMustache $ T.pack $ show totalFiles)
    , ("totalLines", toMustache $ T.pack $ show totalLines)
    , ("totalCoveredLines", toMustache $ T.pack $ show totalCoveredLines)
    , ("totalActiveLines", toMustache $ T.pack $ show totalActiveLines)
    , ("coveragePercentage", toMustache $ T.pack $ printf "%.1f" (fromIntegral coveragePercentage :: Double))
    , ("coverageColor", toMustache $ getCoverageColorHsl coveragePercentage)
    , ("timestamp", toMustache timestamp)
    , ("showCounts", toMustache showCounts)
    , ("files", toMustache filesData)
    ]

-- | Build context for a single file
buildFileContext :: Map FilePath (S.Set Int) -> LineMap -> FilePath -> (FilePath, V.Vector Text) -> Value
buildFileContext runtimeLinesMap covLines commonPrefix (srcPath, srcLines) =
  let
    runtimeLines = fromMaybe mempty $ Map.lookup srcPath runtimeLinesMap
    covered = fromMaybe Map.empty (Map.lookup srcPath covLines)
    activeLines = S.size runtimeLines
    coveredLines = length $ filter (`Map.member` covered) (S.toList runtimeLines)
    coveragePercentage = if activeLines == 0 then 0 else (coveredLines * 100) `div` activeLines

    -- Use relative path for display
    displayPath = makeRelativePath commonPrefix srcPath
    fileId = T.pack $ map (\c -> if c `elem` ("ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789" :: String) then c else '_') displayPath

    linesData = V.toList $ V.imap (buildLineContext runtimeLines covered) srcLines
  in toMustache $ (Map.fromList :: [(Text, Value)] -> Map Text Value)
    [ ("fileId", toMustache fileId)
    , ("filePath", toMustache $ T.pack displayPath)
    , ("activeLines", toMustache $ T.pack $ show activeLines)
    , ("coveredLines", toMustache $ T.pack $ show coveredLines)
    , ("coveragePercentage", toMustache $ T.pack $ printf "%.1f" (fromIntegral coveragePercentage :: Double))
    , ("coverageColor", toMustache $ getCoverageColorHsl coveragePercentage)
    , ("coverageColorAlpha", toMustache $ getCoverageColorAlpha coveragePercentage)
    , ("lines", toMustache linesData)
    ]

-- | Build context for a single line of code
buildLineContext :: S.Set Int -> Map Int LineCoverage -> Int -> Text -> Value
buildLineContext runtimeLines covered lineIndex codeLine =
  let
    lineNum = lineIndex + 1
    lineCov = Map.lookup lineNum covered
    isActive = lineNum `S.member` runtimeLines
    isCovered = isJust lineCov
    -- Count cells, medusa style: executions in successful transactions and in
    -- failed ones, compacted (1.2K) with the exact figure in the tooltip; the
    -- text report keeps full precision
    counts = lineCov >>= (.counts)
    successCount = maybe 0 (\c -> c.execs - c.failedExecs) counts
    failedCount = maybe 0 (.failedExecs) counts
    countsUnknown = isCovered && isNothing counts
    successTitle = "Executed " <> withCommas successCount <> " times in successful transactions"
    failedTitle = "Executed " <> withCommas failedCount <> " times in failed transactions (revert, out of gas, error)"
    rowClass
      | not isActive = Nothing
      | isCovered = Just ("row-line-covered" :: Text)
      | otherwise = Just ("row-line-uncovered" :: Text)

  in toMustache $ (Map.fromList :: [(Text, Value)] -> Map Text Value) $ catMaybes
    [ Just ("lineNumber", toMustache $ T.pack $ show lineNum)
    , Just ("sourceCode", toMustache codeLine)
    , Just ("hasSuccess", toMustache (successCount > 0))
    , Just ("successCount", toMustache (compactCount successCount))
    , Just ("successTitle", toMustache successTitle)
    , Just ("hasFailed", toMustache (failedCount > 0))
    , Just ("failedCount", toMustache (compactCount failedCount))
    , Just ("failedTitle", toMustache failedTitle)
    , Just ("countsUnknown", toMustache countsUnknown)
    , fmap (\v -> ("rowClass", toMustache v)) rowClass
    ]

-- | A count fit for a narrow cell: 999, 1.2K, 3.4M, 5.6B.
compactCount :: Int -> Text
compactCount n
  | n < 1000 = T.pack (show n)
  | n < 1000000 = scaled 1000 "K"
  | n < 1000000000 = scaled 1000000 "M"
  | otherwise = scaled 1000000000 "B"
  where
    scaled :: Int -> Text -> Text
    scaled d unit = T.pack (printf "%.1f" (fromIntegral n / fromIntegral d :: Double)) <> unit

-- | A count with thousands separators, for tooltips.
withCommas :: Int -> Text
withCommas n = T.pack $ reverse $ intercalate "," $ chunksOf3 $ reverse (show n)
  where
    chunksOf3 [] = []
    chunksOf3 xs = let (a, b) = splitAt 3 xs in a : chunksOf3 b

-- | Calculate total statistics across all files
calculateTotalStats :: [(FilePath, V.Vector Text)] -> Map FilePath (S.Set Int) -> LineMap -> (Int, Int, Int)
calculateTotalStats allFiles runtimeLinesMap covLines =
  let
    fileStats (srcPath, srcLines) =
      let runtimeLines = fromMaybe mempty $ Map.lookup srcPath runtimeLinesMap
          covered = fromMaybe Map.empty (Map.lookup srcPath covLines)
          fileTotalLines = V.length srcLines
          activeLines = S.size runtimeLines
          coveredLines = length $ filter (`Map.member` covered) (S.toList runtimeLines)
      in (fileTotalLines, coveredLines, activeLines)

    allStats = map fileStats allFiles
    totalLines = sum $ map (\(t,_,_) -> t) allStats
    totalCoveredLines = sum $ map (\(_,c,_) -> c) allStats
    totalActiveLines = sum $ map (\(_,_,a) -> a) allStats
  in (totalLines, totalCoveredLines, totalActiveLines)

-- | Get HSL color based on coverage percentage
getCoverageColorHsl :: Int -> Text
getCoverageColorHsl percentage
  | percentage < 50 = "hsl(" <> T.pack (show (percentage * 12 `div` 10)) <> ", 90%, 50%)"
  | otherwise = "hsl(" <> T.pack (show (60 + ((percentage - 50) * 12 `div` 10))) <> ", 90%, 45%)"

-- | Get HSL color with alpha based on coverage percentage
getCoverageColorAlpha :: Int -> Text
getCoverageColorAlpha percentage
  | percentage < 50 = "hsla(" <> T.pack (show (percentage * 12 `div` 10)) <> ", 90%, 50%, 0.15)"
  | otherwise = "hsla(" <> T.pack (show (60 + ((percentage - 50) * 12 `div` 10))) <> ", 90%, 45%, 0.15)"
