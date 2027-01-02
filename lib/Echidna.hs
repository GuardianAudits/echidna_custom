module Echidna where

import Control.Concurrent.STM (newBroadcastTChanIO)
import Control.Monad (forM, unless)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.IORef (newIORef)
import Data.Foldable (toList)
import Data.List (find, nub)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Primitive.PrimVar (newPrimVar)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector qualified as V
import GHC.Clock (getMonotonicTimeNSec)
import System.Console.ANSI (hNowSupportsANSI)
import System.Directory (doesDirectoryExist)
import System.Environment (lookupEnv)
import System.FilePath (takeFileName, (</>))
import System.IO (stderr, stdout, hPutStrLn)

import EVM (cheatCode)
import EVM.ABI (AbiValue(AbiAddress))
import EVM.Dapp (DappInfo(..), dappInfo)
import EVM.Effects (TTY(..), ReadConfig(..))
import EVM.Fetch qualified
import EVM.Solidity (BuildOutput(..), Contracts(Contracts), Method(..), Mutability(..), SolcContract(..))
import EVM.Types hiding (Env)

import Echidna.Evm2 (checkWireVersion, newEvm2)
import Echidna.Evm2.Precompiles (hevmSettings)
import Echidna.Types.Engine (Engine(..))
import Echidna.ABI
import Echidna.Cluster.Breaks (newCollector)
import Echidna.Cluster.Setup (mkClusterEnv)
import Echidna.HevmQueue (waitingFolder)
import Echidna.Onchain as Onchain
import Echidna.Output.Corpus
import Echidna.Output.Source (buildRunnableLines)
import Echidna.Solidity
import Echidna.Solidity.Foundry (artifactFolder, enumFunctions)
import Echidna.SourceAnalysis.Literals (ProjectCode(..), dictionaryValues, literalsIn, medusaLiterals, readProjectCode)
import Echidna.SourceAnalysis.Slither
import Echidna.SourceMapping (findSrcForReal)
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Types.Campaign
import Echidna.Types.Cluster (ClusterConf(..))
import Echidna.Types.Config
import Echidna.Types.Core (CoreKind(..), isDeep, isMedusish, kindsIn)
import Echidna.Types.Corpus (emptyCorpus)
import Echidna.Types.Coverage (hitCountBudgetFor, newCovSlot)
import Echidna.Types.Coverage.Atomic (assertWordSize)
import Echidna.Types.Errors (noErrors)
import Echidna.Types.Random
import Echidna.Types.SavedState (emptyPool)
import Echidna.Types.Signature (ContractName, knownBzzrPrefixes)
import Echidna.Types.Solidity
import Echidna.Types.Test (EchidnaTest(..), FailsOn(..), TestType(..))
import Echidna.Types.Tx
import Echidna.Types.World
import Echidna.Worker (getNWorkers)

-- | This function is used to prepare, process, compile and initialize smart contracts for testing.
-- It takes:
-- * A config record
-- * A list of contract files paths for the smart contract code
-- * A contract name (if any)
-- * A seed used during the random generation
-- and returns:
-- * A VM with the contract deployed and ready for testing
-- * A World with all the required data for generating random transactions
-- * A list of Echidna tests to check
-- * A prepopulated dictionary
prepareContract
  :: EConfig
  -> NonEmpty FilePath
  -> BuildOutput
  -> Maybe ContractName
  -> Seed
  -> IO (VM Concrete, Env, GenDict)
prepareContract cfg solFiles buildOutput selectedContract seed = do
  let solConf = cfg.solConf
      campaignConf = cfg.campaignConf
      (Contracts contractMap) = buildOutput.contracts
      contracts = Map.elems contractMap

  mainContract <- selectMainContract solConf selectedContract contracts
  -- A shard also runs sequences with handlers of other shards, so it watches
  -- every handler, not only those it generates.
  let allTests = mkTests solConf { methodFilter = Blacklist [] } campaignConf mainContract
      isShard = maybe False (not . (.isolated)) cfg.clusterConf
  tests <- if isShard then allTests else mkTests solConf campaignConf mainContract
  signatureMap <- mkSignatureMap solConf campaignConf mainContract contracts

  -- run processors
  slitherInfo <- runSlither (NE.head solFiles) solConf
  case find (< minSupportedSolcVersion) slitherInfo.solcVersions of
    Just version | detectVyperVersion version -> pure ()
    Just version                              -> throwM $ OutdatedSolcVersion version
    Nothing -> pure ()

  unless solConf.quiet $ mapM_ (hPutStrLn stderr) $
    withoutSourceHash campaignConf.cores $ (.runtimeCode) <$> contracts

  let -- path/File.sol:Contract
      fileOf contract = T.unpack $ T.dropEnd 1 $ fst $ T.breakOnEnd ":" contract.contractName
      world = mkWorld cfg.solConf cfg.campaignConf.callTestFunctions mainContract signatureMap selectedContract slitherInfo contracts

  env0 <- mkEnv cfg buildOutput tests world (Just slitherInfo)
  isProject <- doesDirectoryExist (NE.head solFiles)
  let root = if isProject then NE.head solFiles else "."
      workersOfFoundry = Foundry `elem` campaignConf.cores
      withSourceNumbers = fromMaybe (length (kindsIn campaignConf.cores) > 1 && null slitherInfo.constantValues) campaignConf.sourceNumbers
  code <- if workersOfFoundry || withSourceNumbers
    then readProjectCode campaignConf.foundryLiteralsFrom (fileOf mainContract) root contracts buildOutput.sources
    else pure env0.projectCode

  -- deploy contracts
  vm <- loadSpecified env0 mainContract contracts
  breakCollector <- forM cfg.clusterConf $ \conf -> allTests >>= \ts -> newCollector vm ts conf
  cluster <- sequence $ if isShard then mkClusterEnv env0 vm <$> cfg.clusterConf <*> breakCollector else Nothing
  -- the functions with enums, of the contracts that are called
  withEnums <- if not workersOfFoundry then pure mempty else do
    artifacts <- artifactFolder solConf.cryticArgs root
    let called = if solConf.allContracts then mapMaybe (findSrcForReal env0.dapp) (Map.elems vm.env.contracts) else [mainContract]
        -- hevm takes an enum for one
        mayHaveOne contract = any (("uint8" `T.isInfixOf`) . encodeSig . \m -> (m.name, snd <$> m.inputs)) contract.abiMap
    Map.fromList <$> forM (filter mayHaveOne $ nub called) (\contract -> (contract.contractName,) <$> enumFunctions artifacts contract)
  let
    env = env0 { cluster, breakCollector, projectCode = code { withEnums } }
    deployedAddresses = Set.fromList $ AbiAddress . forceAddr <$> Map.keys vm.env.contracts
    constants = enhanceConstants slitherInfo
                <> (if withSourceNumbers then dictionaryValues code.literals else mempty)
                <> timeConstants
                <> extremeConstants
                <> staticAddresses solConf
                <> deployedAddresses
    deployedSolcContracts = nub $ mapMaybe (findSrcForReal env.dapp) $ Map.elems vm.env.contracts
    nonViewPureSigs = concatMap (mapMaybe (\ (Method {name, inputs, mutability}) ->
      case mutability of
        View -> Nothing
        Pure -> Nothing
        Payable -> Just (name, map snd inputs)
        NonPayable -> Just (name, map snd inputs))
      . Map.elems . (\ (SolcContract {abiMap}) -> abiMap)) deployedSolcContracts
    -- fuzzing/fuzzer.go:233-238 and :480-515, fuzzing/fuzzer_worker.go:170-180
    ofSource | isEmptySlitherInfo (Just slitherInfo) = medusaLiterals (literalsIn buildOutput.sources)
             | otherwise = medusaConstants slitherInfo
    medusaStart = MedusaStart
      { integers = ofSource.integers
      , others = Set.delete (AbiAddress $ forceAddr cheatCode) $
          (if campaignConf.knownAddresses then Set.filter (not . isAddress) ofSource.others <> Set.filter isAddress constants else ofSource.others)
            <> Set.map AbiAddress (Set.insert solConf.deployer solConf.sender) <> deployedAddresses
      }
    isAddress = \case { AbiAddress _ -> True; _ -> False }
    dict = (mkGenDict env.cfg.campaignConf.dictFreq
                     -- make sure we don't use cheat codes to form fuzzing call sequences
                     (Set.delete (AbiAddress $ forceAddr cheatCode) constants)
                     Set.empty
                     seed
                     (returnTypes contracts)
                     nonViewPureSigs
                     (concatMap (concatMap toList) $ env.world.highSignatureMap : toList env.world.lowSignatureMap))
           { medusaStart, smallSteps = campaignConf.smallSteps, knownAddresses = campaignConf.knownAddresses, fairCorpus = campaignConf.fairCorpus, activeContracts = campaignConf.activeContracts } :: GenDict
  pure (vm, env, dict)

-- | What to say when no contract has the hash of its sources in its metadata. A
-- medusish worker knows a contract by it, see `source_hash` in coverage.rs.
withoutSourceHash :: [CoreKind] -> [ByteString] -> Maybe String
withoutSourceHash cores codes
  | any isMedusish cores && not (any hasHash codes) = Just $
      "WARNING: no contract has a hash of its sources in its metadata (bytecode_hash = \"none\"?). For a medusish worker"
      <> " a contract with other immutables or constructor arguments is then a new one each time, and its corpus fills with copies."
  | otherwise = Nothing
  where hasHash code = any (`BS.isInfixOf` code) knownBzzrPrefixes

-- | The corpus of earlier runs. Its sequences are read one by one, when a
-- worker replays them. A name has its folder: @coverage/123.txt@.
loadInitialCorpus :: Env -> IO [(FilePath, IO (Maybe [Tx]))]
loadInitialCorpus env = do
  case env.cfg.campaignConf.corpusDir of
    Nothing -> pure []
    Just dir -> do
      reproducers <- find (dir </> "reproducers")
      coverage <- find (dir </> "coverage")
      -- failures that hevm had not seen when the last campaign was stopped
      isThere <- doesDirectoryExist (dir </> waitingFolder)
      unsure <- if isThere then find (dir </> waitingFolder) else pure []
      pure (reproducers ++ unsure ++ coverage)
  where
  find dir = do
    files <- findTxs dir
    putStrLn ("Loaded " ++ show (length files) ++ " transaction sequences from " ++ dir)
    pure [ (takeFileName dir </> file, readTxs) | (file, readTxs) <- files ]

instance TTY IO where
  writeOutput = liftIO . putStrLn . T.unpack
  writeErr = liftIO . hPutStrLn stderr . T.unpack

instance ReadConfig IO where
  readConfig = pure hevmSettings

mkEnv :: EConfig -> BuildOutput -> [EchidnaTest] -> World -> Maybe SlitherInfo -> IO Env
mkEnv cfg buildOutput givenTests world slitherInfo = do
  assertWordSize
  codehashMap <- newIORef mempty
  rpcWaits <- newIORef 0
  chainId <- Onchain.fetchChainIdFrom rpcWaits (maybe [] (: cfg.fallbackRpcUrls) cfg.rpcUrl)
  eventQueue <- newBroadcastTChanIO
  bus <- newBroadcastTChanIO
  coverageRefInit <- newIORef mempty
  coverageRefRuntime <- newIORef mempty
  coveragePoints <- newPrimVar 0
  coverageEdgePoints <- newPrimVar 0
  hitCountUsed <- newPrimVar 0
  hevmStopped <- newIORef 0
  unexpectedErrors <- newIORef noErrors
  abortCampaign <- newIORef (const (pure ())) -- see 'Echidna.UI.campaign'
  foundBy <- if length (kindsIn cfg.campaignConf.cores) > 1 || any isMedusish cfg.campaignConf.cores then Just <$> newIORef [] else pure Nothing
  let hitCountBudget = hitCountBudgetFor cfg.campaignConf.hitCounts
  corpusRef <- newIORef emptyCorpus
  otherCorpora <- Map.fromList <$> sequence [ (kind,) <$> newIORef emptyCorpus | kind <- [minBound ..], kind /= Echidna ]
  starts <- if any isDeep cfg.campaignConf.cores then Just <$> newIORef emptyPool else pure Nothing
  initialCorpusReplayRef <- newIORef InitialCorpusReplayComplete
  replayedCalls <- newIORef mempty
  -- One coverage slot per agent (fuzz workers and the optional symbolic
  -- worker) plus a trailing one for deployment-time coverage.
  coverageSlots <- V.generateM (getNWorkers cfg.campaignConf + 1) newCovSlot
  let deploymentSlot = V.last coverageSlots
  let -- To Medusa any revert of a property is a failure, and so is a false. To the
      -- others only an assertion is, and they have to go on when it reverted. So
      -- what medusish workers ask are tests of their own.
      properties = [ test { testType = AssertionTest OnRevertOrFalse signature addr } :: EchidnaTest
                   | any isMedusish cfg.campaignConf.cores
                   , test@EchidnaTest { testType = AssertionTest OnAssertion signature addr } <- givenTests
                   , signature `Set.member` world.medusaFunctions.properties ]
      tests = givenTests <> properties
  testRefs <- traverse newIORef tests
  let asked wanted = [ (ref, abiCalldata (encodeSig signature) mempty) | (ref, EchidnaTest { testType = AssertionTest how signature _ }) <- zip testRefs tests, wanted how signature ]
      foundryInvariants = asked $ \how signature -> how /= OnRevertOrFalse && signature `Set.member` world.invariants
      medusishInvariants = asked $ \how _ -> how == OnRevertOrFalse
  evm2 <- if cfg.campaignConf.engine == Hevm then Nothing <$ checkWireVersion else Just <$> newEvm2 (getNWorkers cfg.campaignConf)
  forkContracts <- newIORef mempty
  fetchSession <- EVM.Fetch.mkSession cfg.campaignConf.corpusDir (fromIntegral <$> cfg.rpcBlock)
  contractNameCache <- newIORef mempty
  seenInteractions <- newIORef Set.empty
  sharedWholeCalls <- newIORef Set.empty
  lastSharedPoints <- newIORef 0
  slotExtrema <- newIORef Map.empty
  storedStatsEnabled <- (== Just "1") <$> lookupEnv "ECHIDNA_STORED_STATS"
  useColor <- hNowSupportsANSI stdout
  -- TODO put in real path
  let dapp = dappInfo "/" buildOutput
      sourceCache = buildOutput.sources
      runnableLines = buildRunnableLines sourceCache (Map.elems dapp.solcByName)
      projectCode = mempty -- see 'prepareContract'
      strategies = Map.fromList [ (kind, strategyFor cfg.campaignConf (isJust starts) kind) | kind <- [minBound .. maxBound] ]
  pure $ Env { cfg, dapp, sourceCache, runnableLines, projectCode, codehashMap, fetchSession, forkContracts, contractNameCache
             , chainId, eventQueue, bus, coverageRefInit, coverageRefRuntime, coveragePoints, coverageEdgePoints, corpusRef, otherCorpora, starts, strategies, seenInteractions, sharedWholeCalls, lastSharedPoints, slotExtrema, storedStatsEnabled, initialCorpusReplayRef, replayedCalls, testRefs, foundryInvariants, medusishInvariants, world
             , hitCountBudget, hitCountUsed
             , coverageSlots, deploymentSlot, slotsRead = Nothing
             , slitherInfo, useColor
             , evm2
             , foundBy
             , hevmQueue = Nothing
             , hevmStopped, rpcWaits, unexpectedErrors, errorClock = getMonotonicTimeNSec, abortCampaign
             , cluster = Nothing
             , breakCollector = Nothing
             }
