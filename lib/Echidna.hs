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
import Data.Maybe (mapMaybe)
import Data.Primitive.PrimVar (newPrimVar)
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Vector qualified as V
import System.Console.ANSI (hNowSupportsANSI)
import System.FilePath ((</>))
import System.IO (stderr, stdout, hPutStrLn)

import EVM (cheatCode)
import EVM.ABI (AbiValue(AbiAddress))
import EVM.Dapp (DappInfo(..), dappInfo)
import EVM.Effects (TTY(..), ReadConfig(..), defaultConfig)
import EVM.Fetch qualified
import EVM.Solidity (BuildOutput(..), Contracts(Contracts), Method(..), Mutability(..), SolcContract(..))
import EVM.Types hiding (Env)

import Echidna.Evm2 (newEvm2)
import Echidna.Types.Engine (Engine(..))
import Echidna.ABI
import Echidna.Cluster.Breaks (newCollector)
import Echidna.Cluster.Setup (mkClusterEnv)
import Echidna.Onchain as Onchain
import Echidna.Output.Corpus
import Echidna.Output.Source (buildRunnableLines)
import Echidna.Solidity
import Echidna.SourceAnalysis.Literals (literalsIn)
import Echidna.SourceAnalysis.Slither
import Echidna.SourceMapping (findSrcForReal)
import Echidna.SymExec.Symbolic (forceAddr)
import Echidna.Types.Campaign
import Echidna.Types.Cluster (ClusterConf(..))
import Echidna.Types.Config
import Echidna.Types.Core (CoreKind(..))
import Echidna.Types.Coverage (hitCountBudgetFor, newCovSlot)
import Echidna.Types.Coverage.Atomic (assertWordSize)
import Echidna.Types.Random
import Echidna.Types.Signature (ContractName, knownBzzrPrefixes)
import Echidna.Types.Solidity
import Echidna.Types.Test (EchidnaTest)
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

  let world = mkWorld cfg.solConf cfg.campaignConf.callTestFunctions mainContract signatureMap selectedContract slitherInfo contracts

  env0 <- mkEnv cfg buildOutput tests world (Just slitherInfo)

  -- deploy contracts
  vm <- loadSpecified env0 mainContract contracts
  breakCollector <- forM cfg.clusterConf $ \conf -> allTests >>= \ts -> newCollector vm ts conf
  cluster <- sequence $ if isShard then mkClusterEnv env0 vm <$> cfg.clusterConf <*> breakCollector else Nothing
  let
    env = env0 { cluster, breakCollector }
    deployedAddresses = Set.fromList $ AbiAddress . forceAddr <$> Map.keys vm.env.contracts
    constants = enhanceConstants slitherInfo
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
          ofSource.others <> Set.map AbiAddress (Set.insert solConf.deployer solConf.sender) <> deployedAddresses
      }
    dict = (mkGenDict env.cfg.campaignConf.dictFreq
                     -- make sure we don't use cheat codes to form fuzzing call sequences
                     (Set.delete (AbiAddress $ forceAddr cheatCode) constants)
                     Set.empty
                     seed
                     (returnTypes contracts)
                     nonViewPureSigs
                     (concatMap (concatMap toList) $ env.world.highSignatureMap : toList env.world.lowSignatureMap))
           { medusaStart }
  pure (vm, env, dict)

-- | What to say when no contract has the hash of its sources in its metadata. A
-- medusish worker knows a contract by it, see `source_hash` in coverage.rs.
withoutSourceHash :: [CoreKind] -> [ByteString] -> Maybe String
withoutSourceHash cores codes
  | Medusish `elem` cores && not (any hasHash codes) = Just $
      "WARNING: no contract has a hash of its sources in its metadata (bytecode_hash = \"none\"?). For a medusish worker"
      <> " a contract with other immutables or constructor arguments is then a new one each time, and its corpus fills with copies."
  | otherwise = Nothing
  where hasHash code = any (`BS.isInfixOf` code) knownBzzrPrefixes

-- | The corpus of earlier runs. Its sequences are read one by one, when a
-- worker replays them.
loadInitialCorpus :: Env -> IO [(FilePath, IO (Maybe [Tx]))]
loadInitialCorpus env = do
  case env.cfg.campaignConf.corpusDir of
    Nothing -> pure []
    Just dir -> do
      reproducers <- find (dir </> "reproducers")
      coverage <- find (dir </> "coverage")
      pure (reproducers ++ coverage)
  where
  find dir = do
    files <- findTxs dir
    putStrLn ("Loaded " ++ show (length files) ++ " transaction sequences from " ++ dir)
    pure files

instance TTY IO where
  writeOutput = liftIO . putStrLn . T.unpack
  writeErr = liftIO . hPutStrLn stderr . T.unpack

instance ReadConfig IO where
  readConfig = pure defaultConfig

mkEnv :: EConfig -> BuildOutput -> [EchidnaTest] -> World -> Maybe SlitherInfo -> IO Env
mkEnv cfg buildOutput tests world slitherInfo = do
  assertWordSize
  codehashMap <- newIORef mempty
  chainId <- Onchain.fetchChainIdFrom (maybe [] (: cfg.fallbackRpcUrls) cfg.rpcUrl)
  eventQueue <- newBroadcastTChanIO
  bus <- newBroadcastTChanIO
  coverageRefInit <- newIORef mempty
  coverageRefRuntime <- newIORef mempty
  coveragePoints <- newPrimVar 0
  coverageEdgePoints <- newPrimVar 0
  hitCountUsed <- newPrimVar 0
  let hitCountBudget = hitCountBudgetFor cfg.campaignConf.hitCounts
  corpusRef <- newIORef mempty
  medusishCorpusRef <- newIORef mempty
  initialCorpusReplayRef <- newIORef InitialCorpusReplayComplete
  -- One coverage slot per agent (fuzz workers and the optional symbolic
  -- worker) plus a trailing one for deployment-time coverage.
  coverageSlots <- V.generateM (getNWorkers cfg.campaignConf + 1) newCovSlot
  let deploymentSlot = V.last coverageSlots
  testRefs <- traverse newIORef tests
  evm2 <- if cfg.campaignConf.engine == Hevm then pure Nothing else Just <$> newEvm2 (getNWorkers cfg.campaignConf)
  forkContracts <- newIORef mempty
  fetchSession <- EVM.Fetch.mkSession cfg.campaignConf.corpusDir (fromIntegral <$> cfg.rpcBlock)
  contractNameCache <- newIORef mempty
  useColor <- hNowSupportsANSI stdout
  -- TODO put in real path
  let dapp = dappInfo "/" buildOutput
      sourceCache = buildOutput.sources
      runnableLines = buildRunnableLines sourceCache (Map.elems dapp.solcByName)
  pure $ Env { cfg, dapp, sourceCache, runnableLines, codehashMap, fetchSession, forkContracts, contractNameCache
             , chainId, eventQueue, bus, coverageRefInit, coverageRefRuntime, coveragePoints, coverageEdgePoints, corpusRef, medusishCorpusRef, initialCorpusReplayRef, testRefs, world
             , hitCountBudget, hitCountUsed
             , coverageSlots, deploymentSlot
             , slitherInfo, useColor
             , evm2
             , cluster = Nothing
             , breakCollector = Nothing
             }
