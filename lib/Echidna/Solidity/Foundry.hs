-- | What Foundry records about its own builds: which compiler built each
-- compilation unit, and which id that compiler gave each of the unit's files.
--
-- A source map names a file by its compiler id. solc numbers a unit's files in
-- path order, which is the order crytic-compile lists them in, so the position
-- of a file in its export is its id. Solar numbers them in another order, so a
-- unit Foundry built with Solar takes its ids from the build-info that
-- crytic-compile read it from.
module Echidna.Solidity.Foundry
  ( Compiler(..)
  , FoundryBuild(..)
  , compilerFromVersion
  , ProjectFolders(..)
  , artifactFolder
  , enumFunctions
  , forgeOut
  , projectFolders
  , keepProjectFolders
  , readFoundryBuilds
  , restoreImmutableReferences
  , foundryOutArg
  , compilerIdsFor
  , foundryPath
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM, guard, (>=>))
import Data.Aeson
  ( FromJSON(..), ToJSON(..), Value(..), eitherDecode, eitherDecodeFileStrict, encode, encodeFile, object, withObject
  , (.=), (.:), (.:?), (.!=) )
import Data.Aeson.Key qualified as Key
import Data.Aeson.Types (Parser, parseMaybe)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.ByteString.Lazy.Char8 qualified as BSL
import Data.Functor ((<&>))
import Data.List (nub, sort)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (catMaybes, fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, makeAbsolute, findExecutable, getHomeDirectory)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath
  (joinPath, normalise, splitDirectories, takeBaseName, takeExtension, takeFileName, (</>))
import System.Process (cwd, proc, readCreateProcessWithExitCode)
import Text.Read (readMaybe)

import EVM.ABI (AbiType)
import EVM.Solidity (BuildOutput(..), Contracts(..), Reference(..), SolcContract(..), parseMethodInput)
import EVM.Types (W256)

data Compiler = Solc | Solar
  deriving (Eq, Show)

-- | Foundry records Solar under versions such as
-- @0.8.38+commit.a2b44354.solar.0.3.0-dev@ and solc under plain ones.
compilerFromVersion :: Text -> Compiler
compilerFromVersion version
  | "solar" `T.isInfixOf` T.toLower version = Solar
  | otherwise = Solc

-- | One Foundry build-info file.
data FoundryBuild = FoundryBuild
  { buildId :: Text
    -- ^ the build-info's file name, which crytic-compile also gives the
    -- unit's export when there are several
  , compiler :: Compiler
  , sourceIds :: Map FilePath Int
    -- ^ the compiler's file ids, keyed by path as Foundry wrote it: relative
    -- to the project root, or absolute for a file outside it
  }
  deriving (Eq, Show)

-- | The builds crytic-compile read for the Foundry project at the given root:
-- every build-info in @<out>/build-info@, where @<out>@ is the
-- @--foundry-out-directory@ crytic-compile was given, or else the active
-- profile's out directory. Each one is a unit of crytic-compile's export.
-- None when the root is not a Foundry project.
readFoundryBuilds :: [String] -> FilePath -> IO [FoundryBuild]
readFoundryBuilds cryticArgs root = do
  isFoundry <- doesFileExist (root </> "foundry.toml")
  if not isFoundry then pure [] else do
    out <- maybe (forgeOut root) pure (foundryOutArg cryticArgs)
    readBuildInfoDir root (root </> out </> "build-info")

-- crytic-compile's combined JSON drops immutable locations. Recover them from
-- the corresponding Foundry artifact, but only when its complete bytecode
-- matches this export. A stale artifact must never mask code bytes.
restoreImmutableReferences :: [String] -> FilePath -> BuildOutput -> IO BuildOutput
restoreImmutableReferences args root original@(BuildOutput (Contracts contracts) sources) = do
  isFoundry <- doesFileExist (root </> "foundry.toml")
  if not isFoundry then pure original else do
    out <- maybe (forgeOut root) pure (foundryOutArg args)
    restored <- traverse (restore (root </> out)) contracts
    pure $ BuildOutput (Contracts restored) sources
  where
  restore out contract
    | BS.null contract.runtimeCode || not (Map.null contract.immutableReferences) = pure contract
    | otherwise = do
        let (source, name) = T.breakOnEnd ":" contract.contractName
            path = out </> takeFileName (T.unpack $ T.dropEnd 1 source)
                       </> T.unpack name <> ".json"
        exists <- doesFileExist path
        artifact <- if exists then either (const Nothing) Just <$> eitherDecodeFileStrict path
                              else pure Nothing
        pure $ case artifact >>= parseMaybe runtimeReferences of
          Just (creation, runtime, refs)
            | matches creation contract.creationCode
            , matches runtime contract.runtimeCode
            , all (validReference $ BS.length contract.runtimeCode) (concat $ Map.elems refs)
            -> contract { immutableReferences = refs }
          _ -> contract

  validReference size (Reference start len) =
    start >= 0 && len > 0 && len <= size && start <= size - len

  matches code bytes =
    T.toLower (maybe code id $ T.stripPrefix "0x" code)
      == TE.decodeUtf8 (Base16.encode bytes)

  runtimeReferences :: Value -> Parser (Text, Text, Map W256 [Reference])
  runtimeReferences = withObject "artifact" $ \artifact -> do
    creation <- artifact .: "bytecode" >>= withObject "creation bytecode" (.: "object")
    deployed <- artifact .: "deployedBytecode"
    withObject "deployed bytecode" (\code ->
      (creation,,) <$> code .: "object" <*> code .:? "immutableReferences" .!= mempty) deployed

-- | Where a Foundry project has its artifacts.
artifactFolder :: [String] -> FilePath -> IO (Maybe FilePath)
artifactFolder args root = do
  isFoundry <- doesFileExist (root </> "foundry.toml")
  if isFoundry then Just . (root </>) <$> maybe (forgeOut root) pure (foundryOutArg args) else pure Nothing

-- | The functions of a contract that take an enum, as the compiler's ABI has
-- them. Only there it stands which enum it is, for hevm it is a @uint8@. From
-- the artifact in this folder; without one from crytic-compile's export, which
-- is too large to be read once more when the project is.
enumFunctions :: Maybe FilePath -> SolcContract -> IO (Map (Text, [AbiType]) Text)
enumFunctions artifacts contract = do
  files <- case artifacts of
    Just folder -> pure [folder </> takeFileName (T.unpack $ T.dropEnd 1 source) </> T.unpack name <> ".json"]
    Nothing -> do
      exists <- doesDirectoryExist "crytic-export"
      if exists then map ("crytic-export" </>) . filter ((== ".json") . takeExtension) <$> listDirectory "crytic-export" else pure []
  Map.unions <$> traverse (fmap (maybe mempty withEnum . (>>= abiIn)) . readJson) files
  where
  (source, name) = T.breakOnEnd ":" contract.contractName
  readJson path = do
    exists <- doesFileExist path
    if exists then either (const Nothing) Just <$> eitherDecodeFileStrict path else pure Nothing
  -- the export has it as text
  abiIn = parseMaybe $ withObject "contract" $ \file -> do
    abi <- file .:? "contracts" >>= maybe (file .: "abi") ((.: Key.fromText contract.contractName) >=> (.: "abi"))
    case abi of
      String text -> either fail pure $ eitherDecode $ BSL.fromStrict $ TE.encodeUtf8 text
      _ -> parseJSON abi
  withEnum :: [Value] -> Map (Text, [AbiType]) Text
  withEnum entries = Map.fromList
    [ ((method, snd . parseMethodInput <$> inputs), TE.decodeUtf8 $ BSL.toStrict $ encode entry)
    | entry <- entries
    , Just (method, inputs) <- [parseMaybe function entry]
    , "\"internalType\":\"enum " `BS.isInfixOf` BSL.toStrict (encode inputs) ]
  function :: Value -> Parser (Text, [Value])
  function = withObject "function" $ \entry -> do
    kind <- entry .: "type"
    guard $ kind == ("function" :: Text)
    (,) <$> entry .: "name" <*> entry .: "inputs"

-- | The out directory crytic-compile's @--foundry-out-directory@ names.
foundryOutArg :: [String] -> Maybe FilePath
foundryOutArg args = listToMaybe $ mapMaybe outDir (zip args (drop 1 args <> [""]))
  where
  outDir ("--foundry-out-directory", dir) | not (null dir) = Just dir
  outDir (arg, _) = T.unpack <$> T.stripPrefix "--foundry-out-directory=" (T.pack arg)

-- | The folders of the active profile, as they are written in foundry.toml.
data ProjectFolders = ProjectFolders
  { profile :: Text
  , out :: FilePath
  , src, test :: FilePath
  , remappings :: [Text]
    -- ^ @name/=lib/name/@, with that an import begins
  } deriving (Eq, Show)

instance FromJSON ProjectFolders where
  parseJSON = withObject "forge config" $ \o -> ProjectFolders
    <$> o .:? "profile" .!= standard.profile
    <*> o .:? "out" .!= standard.out
    <*> o .:? "src" .!= standard.src
    <*> o .:? "test" .!= standard.test
    <*> o .:? "remappings" .!= standard.remappings
    where standard = standardFolders

instance ToJSON ProjectFolders where
  toJSON folders = object ["profile" .= folders.profile, "out" .= folders.out, "src" .= folders.src, "test" .= folders.test, "remappings" .= folders.remappings]

-- | Those of Foundry when foundry.toml does not name others.
standardFolders :: ProjectFolders
standardFolders = ProjectFolders { profile = "default", out = "out", src = "src", test = "test", remappings = [] }

-- | The active profile's out directory, as @forge config@ resolves it, or
-- Foundry's default when forge can't tell.
forgeOut :: FilePath -> IO FilePath
forgeOut root = (.out) . fromMaybe standardFolders <$> askForge root

-- | The folders of a project, if it has a foundry.toml and forge can read it.
projectFolders :: FilePath -> IO (Maybe ProjectFolders)
projectFolders root = do
  isFoundry <- doesFileExist (root </> "foundry.toml")
  if isFoundry then askForge root else pure Nothing

-- | Write down what forge says, for a host that has a copy of the project but no
-- forge, or not the environment of the build.
keepProjectFolders :: FilePath -> IO ()
keepProjectFolders root = projectFolders root >>= mapM_ (encodeFile $ root </> foldersFile)

foldersFile :: FilePath
foldersFile = ".foundry-folders.json"

askForge :: FilePath -> IO (Maybe ProjectFolders)
askForge root = do
  kept <- doesFileExist (root </> foldersFile)
  if kept then either (const Nothing) Just <$> eitherDecodeFileStrict (root </> foldersFile) else runForgeConfig root

runForgeConfig :: FilePath -> IO (Maybe ProjectFolders)
runForgeConfig root = do
  profile <- maybe standardFolders.profile T.pack <$> lookupEnv "FOUNDRY_PROFILE"
  forgeExe <- findExecutable "forge" >>= \case
    Just exe -> pure exe
    Nothing -> do
      home <- getHomeDirectory
      let fallback = home </> ".foundry" </> "bin" </> "forge"
      exists <- doesFileExist fallback
      pure $ if exists then fallback else "forge"
  result <- try (readCreateProcessWithExitCode (proc forgeExe ["config", "--json"]) { cwd = Just root } "")
  pure $ case result :: Either IOException (ExitCode, String, String) of
    Right (ExitSuccess, answer, _) | Right folders <- eitherDecode (BSL.pack answer) -> Just folders { profile }
    _ -> Nothing

-- | Every readable build-info file in a directory.
readBuildInfoDir :: FilePath -> FilePath -> IO [FoundryBuild]
readBuildInfoDir root dir = do
  exists <- doesDirectoryExist dir
  if not exists then pure [] else do
    files <- sort . filter ((== ".json") . takeExtension) <$> listDirectory dir
    absRoot <- makeAbsolute root
    fmap catMaybes $ forM files $ \file -> do
      info <- either (const Nothing) Just <$> eitherDecodeFileStrict (dir </> file)
      pure $ info <&> \(BuildInfo version ids) -> FoundryBuild
        { buildId = T.pack (takeBaseName file)
        , compiler = maybe Solc compilerFromVersion version
        , sourceIds = Map.mapKeys (foundryPath absRoot) ids
        }

-- | A build-info file's compiler version and file ids, keyed by path relative
-- to the project root. Newer Foundry versions write the ids as
-- @source_id_to_path@, older ones only in the compiler output.
data BuildInfo = BuildInfo
  { version :: Maybe Text
  , ids :: Map FilePath Int
  }

instance FromJSON BuildInfo where
  parseJSON = withObject "build-info" $ \o -> do
    version <- o .:? "solcLongVersion"
    ids <- o .:? "source_id_to_path" >>= \case
      Just byId -> Map.fromList <$> mapM swap (Map.toList (byId :: Map Text FilePath))
      Nothing -> do
        output <- o .: "output"
        sources <- output .: "sources" :: Parser (Map FilePath Value)
        traverse (withObject "source" (.: "id")) sources
    pure BuildInfo { version, ids }
    where
    swap (i, path) = maybe (fail $ "source id is not a number: " <> T.unpack i)
                           (pure . (path,)) (readMaybe (T.unpack i))

-- | A file outside the project root is written relative to it (@../x.sol@),
-- so it is turned into an absolute path, without resolving links: the case of
-- a path matters, since two imports of one file that differ only in case are
-- two files to the compiler.
foundryPath :: FilePath -> FilePath -> FilePath
foundryPath absRoot path
  | ".." `elem` splitDirectories path = collapse (absRoot </> path)
  | otherwise = normalise path
  where
  collapse = joinPath . reverse . foldl step [] . splitDirectories
  step (dir : dirs) ".." | dir /= "/" = dirs
  step dirs "." = dirs
  step dirs part = part : dirs

-- | The compiler ids of a unit's files, keyed by the ids hevm gave them, when
-- Foundry built the unit with Solar. The unit is the build that lists exactly
-- its files: crytic-compile's paths may be absolute, so each one matches the
-- longest trailing part of it that the build lists. 'Left' explains why a
-- Solar unit could not be matched; 'Right Nothing' means the unit's position
-- ids are already the compiler's.
compilerIdsFor :: [FoundryBuild] -> Map Int FilePath -> Either String (Maybe (Map Int Int))
compilerIdsFor builds files =
  case nub [ (b.compiler, ids) | b <- builds, Just ids <- [idsIn b] ] of
    [] | any ((== Solar) . (.compiler)) builds ->
           Left "no Solar build-info lists exactly this unit's files"
       | otherwise -> Right Nothing
    [(Solc, _)] -> Right Nothing
    [(Solar, ids)] -> Right (Just ids)
    matches
      | all ((== Solc) . fst) matches -> Right Nothing
      | otherwise ->
          Left "several build-infos list this unit's files with different ids"
  where
  idsIn build = do
    guard (Map.size build.sourceIds == Map.size files)
    ids <- traverse (lookupPathSuffix build.sourceIds) files
    guard (length (nub (Map.elems ids)) == Map.size ids)
    pure ids

-- | The entry for the longest trailing part of a path that the map lists.
lookupPathSuffix :: Map FilePath a -> FilePath -> Maybe a
lookupPathSuffix m path = listToMaybe $ mapMaybe (`Map.lookup` m) suffixes
  where
  parts = splitDirectories (normalise path)
  suffixes = [joinPath (drop n parts) | n <- [0 .. length parts - 1]]
