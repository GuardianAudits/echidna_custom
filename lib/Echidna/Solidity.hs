module Echidna.Solidity where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Catch (MonadThrow(..))
import Control.Monad.Extra (whenM)
import Control.Monad.Reader (ReaderT(runReaderT))
import Control.Monad.ST (stToIO)
import Control.Monad.State (runStateT)
import Data.ByteString qualified as BS
import Data.Foldable (toList)
import Data.IORef (newIORef, readIORef)
import Data.List (find, mapAccumL, partition, isSuffixOf, sort, (\\))
import Data.List.NonEmpty (NonEmpty((:|)))
import Data.List.NonEmpty qualified as NE
import Data.List.NonEmpty.Extra qualified as NEE
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (isNothing, catMaybes, listToMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text, isPrefixOf, isSuffixOf, append)
import Data.Text qualified as T
import Optics.Core hiding (filtered)
import System.Directory
  (doesDirectoryExist, doesFileExist, findExecutable, listDirectory, removeFile)
import System.Exit (ExitCode(..))
import System.FilePath (joinPath, splitDirectories, (</>))
import System.FilePath qualified as FP
import System.FilePath.Posix qualified as FPP
import System.IO (IOMode(..), hPutStrLn, openFile)
import System.IO qualified as IO
import System.Info (os)
import System.Process (StdStream(..), readCreateProcessWithExitCode, proc, std_err)

import EVM (initialContract, currentContract)
import EVM.ABI
import EVM.Effects (runApp)
import EVM.Format (showTraceTree)
import EVM.Solidity
import EVM.Types hiding (Env)

import Echidna.ABI
  ( encodeSig, encodeSigWithName, hashSig, fallback
  , commonTypeSizes, mkValidAbiInt, mkValidAbiUInt )
import Echidna.Deploy (deployContracts, deployBytecodes)
import Echidna.Exec (execTxOrThrow, execTxWithCov, initialVM)
import Echidna.Solidity.Foundry
  (FoundryBuild(..), compilerIdsFor, readFoundryBuilds, restoreImmutableReferences)
import Echidna.SourceAnalysis.Slither
import Echidna.Test (createTests, isAssertionMode, isPropertyMode, isFoundryMode, isOptimizationMode)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core qualified as Core
import Echidna.Types.Signature
  (isInvariant, ContractName, SolSignature, SignatureMap, FunctionName, isEntryPoint)
import Echidna.Types.Solidity
import Echidna.Types.Test (TestMode, EchidnaTest(..))
import Echidna.Types.Tx
  ( basicTx, createTxWithValue, unlimitedGasPerBlock, initialTimestamp
  , initialBlockNumber )
import Echidna.Types.World (MedusaFunctions(..), World(..))
import Echidna.Utility (applyAnsiColor, measureIO)

-- | Read the crytic-compile exports in a directory, one per compilation unit.
--
-- hevm numbers a unit's files by their position in its sourceList. For solc
-- that is the compiler's id order. Solar numbers files in another order, which
-- crytic-compile only follows from 0.4.0 on, so a unit that Foundry built with
-- Solar takes its ids from its Foundry build-info instead (see
-- "Echidna.Solidity.Foundry"). Every unit numbers its files from 0, so each
-- one then gets its own id range: merging them as they are would map one
-- unit's ids to another unit's files.
readSolcBatch :: [FoundryBuild] -> FilePath -> IO [BuildOutput]
readSolcBatch builds d = do
  fs <- sort . filter (".json" `Data.List.isSuffixOf`) <$> listDirectory d
  units <- forM fs $ \f -> parseOne f >>= useFoundryIds builds f
  pure $ snd $ mapAccumL separateUnit 0 units
  where
  parseOne f =
    runApp $ readSolc CombinedJSON "" (d </> f) >>= \case
      Right buildOutput -> pure buildOutput
      Left e ->
        error $ "Failed to parse combined JSON file " <> (d </> f) <> "\n" <> e

-- | Re-key a unit's source files by the ids its compiler gave them, when
-- Foundry built it with Solar. Its source maps already use those ids.
useFoundryIds :: [FoundryBuild] -> FilePath -> BuildOutput -> IO BuildOutput
useFoundryIds [] _ buildOutput = pure buildOutput
useFoundryIds builds exportFile buildOutput@(BuildOutput contracts sources) =
  case compilerIdsFor candidates (fst <$> sources.files) of
    Right Nothing -> pure buildOutput
    Right (Just ids) ->
      let rekey = Map.mapKeys (\i -> Map.findWithDefault i i ids)
      in pure $ BuildOutput contracts $ sources & #files %~ rekey & #lines %~ rekey
    Left reason -> do
      hPutStrLn IO.stderr $ "WARNING: " <> exportFile <> ": " <> reason
        <> ", so its coverage may be reported on the wrong files"
      pure buildOutput
  where
  -- With several units, crytic-compile names each export after its build-info.
  candidates = case filter ((== T.pack (FP.takeBaseName exportFile)) . (.buildId)) builds of
    [] -> builds
    named -> named

-- | Move a unit's file ids up by the given base, in its source files and in
-- every source map, and return the base for the next unit.
separateUnit :: Int -> BuildOutput -> (Int, BuildOutput)
separateUnit base (BuildOutput (Contracts contracts) sources) =
  ( base + idCount
  , BuildOutput (Contracts (shiftContract <$> contracts))
                (sources & #files %~ Map.mapKeys (+ base) & #lines %~ Map.mapKeys (+ base))
  )
  where
  srcMaps c = toList c.runtimeSrcmap <> toList c.creationSrcmap
  -- Source maps can name files that are not in the cache, such as solc's
  -- generated sources, so the range covers those ids too.
  idCount = 1 + maximum ((-1) : Map.keys sources.files
                                <> [file | c <- Map.elems contracts, SM _ _ file _ _ <- srcMaps c])
  shiftContract c = c & #runtimeSrcmap %~ fmap shiftSrcMap & #creationSrcmap %~ fmap shiftSrcMap
  shiftSrcMap (SM offset len file jump depth)
    | file >= 0 = SM offset len (file + base) jump depth
  shiftSrcMap sm = sm

-- | Given a list of files, use its extension to check if it is a precompiled
-- contract or try to compile it and get a list of its contracts and a list of source
-- cache, throwing exceptions if necessary.
compileContracts
  :: SolConf
  -> NonEmpty FilePath
  -> IO BuildOutput
compileContracts solConf fp = do
  path <- findExecutable "crytic-compile" >>= \case
    Nothing -> throwM NoCryticCompile
    Just path -> pure path

  let
    usual = ["--solc-disable-warnings", "--export-format", "solc"]
    solargs = solConf.solcArgs ++ linkLibraries solConf.solcLibs & (usual ++) .
              (\sa -> if null sa then [] else ["--solc-args", sa])
    compileOne :: FilePath -> IO BuildOutput
    compileOne x = do
      stderr <- if solConf.quiet
                   then UseHandle <$> openFile nullFilePath WriteMode
                   else pure Inherit
      (ec, out, err) <- measureIO solConf.quiet ("Compiling `" <> x <> "`") $ do
        readCreateProcessWithExitCode
          (proc path $ (solConf.cryticArgs ++ solargs) |> x) {std_err = stderr} ""
      case ec of
        ExitSuccess -> readCompiled solConf x
        ExitFailure _ -> throwM $ CompileFailure out err

    -- | OS-specific path to the "null" file, which accepts writes without storing them
    nullFilePath :: String
    nullFilePath = if os == "mingw32" then "\\\\.\\NUL" else "/dev/null"
  -- clean up previous artifact files
  removeJsonFiles "crytic-export"
  mconcat . NE.toList <$> mapM compileOne fp

-- | Read what crytic-compile left in @crytic-export@, and Foundry next to it.
-- On its own this needs no compiler: a copy of a compiled project will do.
readCompiled :: SolConf -> FilePath -> IO BuildOutput
readCompiled solConf x = do
  isProject <- doesDirectoryExist x
  builds <- if isProject then readFoundryBuilds solConf.cryticArgs x else pure []
  output <- mconcat <$> readSolcBatch builds "crytic-export"
  if isProject then restoreImmutableReferences solConf.cryticArgs x output
               else pure output

removeJsonFiles :: FilePath -> IO ()
removeJsonFiles dir =
  whenM (doesDirectoryExist dir) $ do
    files <- listDirectory dir
    forM_ files $ \file ->
      when (".json" `Data.List.isSuffixOf` file) $ do
        let path = dir </> file
        whenM (doesFileExist path) $ removeFile path

staticAddresses :: SolConf -> Set AbiValue
staticAddresses SolConf{contractAddr, deployer, sender} =
  Set.map AbiAddress $
    Set.union sender (Set.fromList [contractAddr, deployer, 0x0])

populateAddresses :: Set Addr -> Integer -> VM Concrete -> VM Concrete
populateAddresses addrs b vm =
  Set.foldl' (\vm' addr ->
    if deployed addr
       then vm'
       else vm' & set (#env % #contracts % at (LitAddr addr)) (Just account)
  ) vm addrs
  where
    account =
      initialContract (RuntimeCode (ConcreteRuntimeCode mempty))
        & set #nonce (Just 0)
        & set #balance (Lit $ fromInteger b)
    deployed addr = LitAddr addr `Map.member` vm.env.contracts

-- | Address to load the first library
addrLibrary :: Addr
addrLibrary = 0xff

-- | Generate a string to use as argument in solc to link libraries starting from addrLibrary
linkLibraries :: [String] -> String
linkLibraries [] = ""
linkLibraries ls = "--libraries " ++
  concatMap (\(i,x) -> concat [x, ":", show $ addrLibrary + i, ","]) (zip [0..] ls)

-- | Filter methods using a whitelist/blacklist
filterMethods :: Text -> Filter -> NonEmpty SolSignature -> [SolSignature]
filterMethods _ f@(Whitelist [])  _ = error $ show $ InvalidMethodFilters f
filterMethods contractName (Whitelist ic) ms =
  NE.filter (\s -> encodeSigWithName contractName s `elem` ic) ms
filterMethods contractName (Blacklist ig) ms =
  NE.filter (\s -> encodeSigWithName contractName s `notElem` ig) ms

-- | Filter methods for foundry mode. Per Foundry conventions:
-- - Functions prefixed with "test" are test functions (unit or fuzz).
--   Fuzz tests are distinguished by having at least one parameter.
--   See: https://book.getfoundry.sh/forge/fuzz-testing
-- - Functions prefixed with "invariant_" are invariant tests, called in
--   randomized sequences to verify properties that must always hold.
--   See: https://book.getfoundry.sh/forge/invariant-testing
-- - Other functions with arguments are kept as callable targets for
--   invariant test campaigns.
--
-- The set of callable functions depends on @seqLen@, mirroring how tests are
-- selected in 'Echidna.Test.createTests':
-- - In fuzz mode (@seqLen == 1@) each "test" function is itself the fuzz
--   target and is called directly by the fuzzer. Only "test" functions with
--   at least one parameter are kept; calling other functions (e.g. handlers
--   like @mint@) would only waste effort since no test checks them.
-- - In invariant mode (@seqLen > 1@) the "invariant_" functions plus any
--   state-mutating handlers (functions with arguments) make up the callable
--   set, which is exercised in randomized sequences.
filterMethodsWithArgs :: Int -> NonEmpty SolSignature -> NonEmpty SolSignature
filterMethodsWithArgs seqLen ms =
  case NE.filter keep ms of
    [] -> error "No foundry tests found"
    fs -> NE.fromList fs
  where
    keep (n, xs)
      | seqLen == 1 = T.isPrefixOf "test" n && not (null xs)
      | otherwise   = T.isPrefixOf "test" n || T.isPrefixOf "invariant_" n || not (null xs)

abiOf :: Text -> SolcContract -> NonEmpty SolSignature
abiOf pref solcContract =
  fallback :|
    filter (not . isPrefixOf pref . fst)
           (Map.elems solcContract.abiMap <&> \method -> (method.name, snd <$> method.inputs))

-- | Given an optional contract name and a list of 'SolcContract's, try to load the specified
-- contract, or, if not provided, the first contract in the list, into a 'VM' usable for Echidna
-- testing and extract an ABI and list of tests. Throws exceptions if anything returned doesn't look
-- usable for Echidna. NOTE: Contract names passed to this function should be prefixed by the
-- filename their code is in, plus a colon.
--
-- Foundry workers take keys and values of the storage as arguments. In Foundry a slot that
-- was only read, and is zero, belongs to the state as well, so for them it is added here.
loadSpecified
  :: Env
  -> SolcContract
  -> [SolcContract]
  -> IO (VM Concrete)
loadSpecified env mainContract cs = do
  let solConf = env.cfg.solConf

  -- Set up initial VM with chosen contract
  -- need to use snd to add to ABI dict
  initVM <- stToIO $ initialVM solConf.allowFFI
  let vm = initVM & #block % #gaslimit .~ unlimitedGasPerBlock
                  & #block % #maxCodeSize .~ fromIntegral solConf.codeSize

  let blank = populateAddresses (Set.insert solConf.deployer solConf.sender)
                                solConf.balanceAddr vm

  unless (null mainContract.constructorInputs) $
    throwM $ ConstructorArgs (show mainContract.constructorInputs)

  -- Select libraries
  ls <- mapM (chooseContract cs . Just . T.pack) solConf.solcLibs

  noted <- if Core.Foundry `elem` env.cfg.campaignConf.cores then Just <$> newIORef mempty else pure Nothing
  let addSlotsRead = maybe pure (\ref vm' -> (`withSlots` vm') <$> liftIO (readIORef ref)) noted

  flip runReaderT env { slotsRead = noted } $ do
    -- library deployment
    vm0 <- deployContracts (zip [addrLibrary ..] ls) solConf.deployer blank

    -- additional contract deployment (by name)
    cs' <- mapM ((chooseContract cs . Just) . T.pack . snd) solConf.deployContracts
    vm1 <- deployContracts (zip (map fst solConf.deployContracts) cs') solConf.deployer vm0

    -- additional contract deployment (bytecode)
    vm2 <- deployBytecodes solConf.deployBytecodes solConf.deployer vm1

    -- main contract deployment
    let
      coverageEnabled = env.cfg.campaignConf.coverageEnabled
      deployTx = createTxWithValue
                    mainContract.creationCode
                    solConf.deployer
                    solConf.contractAddr
                    unlimitedGasPerBlock
                    (fromIntegral solConf.balanceContract)
                    (0, 0)
      deployment = if coverageEnabled then snd <$> runStateT (execTxWithCov env.deploymentSlot deployTx) vm2 else snd <$> execTxOrThrow vm2 deployTx

    vm3 <- deployment
    let deployTrace = applyAnsiColor env.useColor (showTraceTree env.dapp vm3)
    case currentContract vm3 of
      Nothing -> throwM $ DeploymentFailed solConf.contractAddr deployTrace
      Just c | not (hasRuntimeCode c) ->
        -- The constructor finished without returning runtime code, so there
        -- is nothing to call and no test can run against the contract.
        throwM $ DeploymentFailed solConf.contractAddr $
          "The constructor returned no runtime code.\n" <> deployTrace
      Just _ -> pure ()

    -- Run setUp function
    let
      abi = Map.elems mainContract.abiMap <&> \method -> (method.name, snd <$> method.inputs)
      transaction = execTxOrThrow vm3 $ uncurry basicTx
                                           setUpFunction
                                           solConf.deployer
                                           solConf.contractAddr
                                           unlimitedGasPerBlock
                                           (0, 0)
    -- Call setUp() for any contract that has IS_TEST() in its ABI, regardless of
    -- test mode. Contracts following the Foundry/dapptools convention (IS_TEST)
    -- expect setUp() to run even in assertion or property mode.
    when (isFoundryMode solConf.testMode && is_testFunction `notElem` abi) $
      liftIO $ putStrLn "Warning: running in Foundry mode but contract does not have IS_TEST(). setUp() will not be called."
    vm4 <- if is_testFunction `elem` abi && setUpFunction `elem` abi
              then snd <$> transaction
              else pure vm3

    case vm4.result of
      Just (VMFailure _) -> throwM $ SetUpCallFailed $
        applyAnsiColor env.useColor (showTraceTree env.dapp vm4)
      _ -> addSlotsRead vm4

  where
    setUpFunction = ("setUp", [])
    is_testFunction = ("IS_TEST", [])

-- | With these slots, zero where nothing was stored. Not those of a live chain: what
-- is missing there is not known.
withSlots :: Set (Addr, W256) -> VM Concrete -> VM Concrete
withSlots slots = #env % #contracts %~ Map.mapWithKey add
  where
    byContract :: Map (Expr EAddr) (Map W256 W256)
    byContract = Map.fromListWith Map.union [ (LitAddr addr, Map.singleton slot 0) | (addr, slot) <- Set.toList slots ]
    add addr contract = case (Map.lookup addr byContract, contract.storage) of
      (Just zeros, ConcreteStore stored) | not contract.external -> contract & #storage .~ ConcreteStore (Map.union stored zeros)
      _ -> contract


selectMainContract
  :: SolConf
  -> Maybe ContractName
  -> [SolcContract]
  -> IO SolcContract
selectMainContract solConf name cs = do
  -- Pick contract to load
  mainContract <- chooseContract cs name
  when (isNothing name && length cs > 1 && not solConf.quiet) $
    putStrLn "Multiple contracts found, only analyzing the first"
  unless solConf.quiet $
    putStrLn $ "Analyzing contract: " <> T.unpack mainContract.contractName
  when (mainContract.creationCode == mempty) $
    throwM (NoBytecode mainContract.contractName)
  pure mainContract

mkSignatureMap
  :: SolConf
  -> CampaignConf
  -> SolcContract
  -> [SolcContract]
  -> IO SignatureMap
mkSignatureMap solConf campaignConf mainContract contracts = do
  let
    -- Filter ABI according to the config options
    fabiOfc = if isFoundryMode solConf.testMode
                then NE.toList $ filterMethodsWithArgs campaignConf.seqLen (abiOf solConf.prefix mainContract)
                else filterMethods mainContract.contractName solConf.methodFilter $
                       abiOf solConf.prefix mainContract
    -- Construct ABI mapping for World
    abiMapping =
      if solConf.allContracts then
        Map.fromList $ mapMaybe (\contract ->
            let filtered = filterMethods contract.contractName
                                         solConf.methodFilter
                                         (abiOf solConf.prefix contract)
            in (contract.runtimeCodehash,) <$> NE.nonEmpty filtered)
          contracts
      else
        case NE.nonEmpty fabiOfc of
          Just ne -> Map.singleton mainContract.runtimeCodehash ne
          Nothing -> mempty
  when (null abiMapping && isFoundryMode solConf.testMode) $
    throwM NoTests
  when (Map.null abiMapping) $
    throwM $ InvalidMethodFilters solConf.methodFilter
  pure abiMapping

-- | Whether a deployed contract holds runtime code that can be called.
hasRuntimeCode :: Contract -> Bool
hasRuntimeCode c = case c.code of
  RuntimeCode (ConcreteRuntimeCode bs) -> not (BS.null bs)
  RuntimeCode (SymbolicRuntimeCode ops) -> not (null ops)
  _ -> False

mkTests
  :: SolConf
  -> CampaignConf
  -> SolcContract
  -> IO [EchidnaTest]
mkTests solConf campaignConf mainContract = do
  let
    -- generate the complete abi mapping
    abi = Map.elems mainContract.abiMap <&> \method -> (method.name, snd <$> method.inputs)
    (tests, funs) = partition (isPrefixOf solConf.prefix . fst) abi
    -- Filter again for foundry tests or assertions checking if enabled
    neFuns = filterMethods mainContract.contractName
                           solConf.methodFilter
                           (fallback NE.:| funs)
    testNames = fst <$> tests

  when (null abi) $
    throwM NoFuncs
  when (null tests && isPropertyMode solConf.testMode) $
    throwM NoTests

  case find (not . null . snd) tests of
    Just (t, _) -> throwM $ TestArgsFound t
    Nothing -> pure ()

  -- Check that property functions return bool
  when (isPropertyMode solConf.testMode) $
    forM_ (Map.elems mainContract.abiMap) $ \method ->
      when (solConf.prefix `T.isPrefixOf` method.name && map snd method.output /= [AbiBoolType]) $
        throwM $ PropertyWithoutReturn method.name

  -- Check that optimization functions return int256
  when (isOptimizationMode solConf.testMode) $
    forM_ (Map.elems mainContract.abiMap) $ \method ->
      when (solConf.prefix `T.isPrefixOf` method.name && map snd method.output /= [AbiIntType 256]) $
        throwM $ OptimizationWithWrongReturn method.name

  pure $ createTests solConf.testMode
                     solConf.testDestruction
                     testNames
                     campaignConf.seqLen
                     solConf.contractAddr
                     neFuns

-- | Given a list of contracts and a requested contract name, pick a contract.
-- See 'loadSpecified' for more information.
chooseContract :: (MonadThrow m) => [SolcContract] -> Maybe Text -> m SolcContract
chooseContract [] _ = throwM NoContracts
chooseContract (c:_) Nothing = pure c
chooseContract cs (Just n) =
  maybe (throwM $ ContractNotFound n) pure $
    find isMatch cs
  where
    isMatch s =
      (Data.Text.isSuffixOf (contractId rewriteOsPathSeparators) . (.contractName)) s ||
      (Data.Text.isSuffixOf (contractId rewritePosixPathSeparators) . (.contractName)) s
    contractId rewrite
      | T.any (== ':') n =
        let (splitPath, splitName) = T.breakOn ":" n
        in rewrite splitPath `T.append` splitName
      | otherwise = ":" `append` n

    rewriteOsPathSeparators = T.pack . joinPath . splitDirectories . T.unpack
    rewritePosixPathSeparators = T.pack . FPP.joinPath . FPP.splitDirectories . T.unpack

-- | Given the results of 'loadSolidity', assuming a single-contract test, get everything ready
-- for running a 'Campaign' against the tests found.
mkWorld
  :: SolConf
  -> Bool -- ^ callTestFunctions
  -> SolcContract -- ^ the one that has the tests
  -> SignatureMap
  -> Maybe ContractName
  -> SlitherInfo
  -> [SolcContract]
  -> World
mkWorld SolConf{sender, testMode, methodFilter} callTests mainContract sigMap maybeContract slitherInfo contracts =
  let
    eventMap = Map.unions $ map (.eventMap) contracts
    payableSigs = filterResults maybeContract slitherInfo.payableFunctions
    payableInAbi = Set.fromList
      [ signatureOf method | contract <- contracts, method <- Map.elems contract.abiMap, method.mutability == Payable ]
    assertSigs = filterResults maybeContract (assertFunctionList <$> slitherInfo.asserts)
    as = if isAssertionMode testMode then filterResults maybeContract (assertFunctionList <$> slitherInfo.asserts) else []
    cs = if isFoundryMode testMode then [] else filterResults maybeContract slitherInfo.constantFunctions \\ as
    callable = filterFallbacks slitherInfo.fallbackDefined slitherInfo.receiveDefined contracts sigMap
    (highSignatureMap, lowSignatureMap) = prepareHashMaps cs as callable
    -- with a list the suite says itself what to call, and only that is callable
    mayChoose = case methodFilter of { Whitelist _ -> const True; Blacklist _ -> isEntryPoint callTests }
    -- what the lists of the suite leave of the tested contract
    listed = Set.fromList $ maybe [] (filterMethods mainContract.contractName methodFilter) $
      NE.nonEmpty [ signatureOf method | method <- Map.elems mainContract.abiMap ]
  in World { senders = sender
           , highSignatureMap
           , lowSignatureMap
           , payableSigs
           , payableInAbi
           , medusaFunctions = groupFunctions testMode mayChoose listed mainContract contracts callable
           , assertSigs
           , eventMap
           , invariants = Set.filter (isInvariant $ isFoundryTest mainContract) listed
           }

-- | Whether it inherits the test contract of forge-std or ds-test.
isFoundryTest :: SolcContract -> Bool
isFoundryTest contract = any ((== "IS_TEST") . (.name)) contract.abiMap

-- | Who is in which group. Only in assertion mode a property is a test of its own
-- and can be asked, see 'Echidna.Types.Test.AssertionTest'.
groupFunctions :: TestMode -> (SolSignature -> Bool) -> Set SolSignature -> SolcContract -> [SolcContract] -> SignatureMap -> MedusaFunctions
groupFunctions testMode mayChoose listed mainContract contracts callable = MedusaFunctions
  { changing = those (\hash sig -> sig /= fallback && not (isView hash sig) && not (isProperty hash sig))
  , views = those (\hash sig -> isView hash sig && not (isProperty hash sig))
  , fallbacks = those (\_ sig -> sig == fallback)
  , properties
  , leftOut = Set.fromList
      [ sig | (hash, sigs) <- Map.toList callable, sig <- NE.toList sigs, not (isChosen hash sig), not (isProperty hash sig) ]
  }
  where
  those wanted = Map.mapMaybeWithKey (\hash -> NE.nonEmpty . NE.filter (\sig -> isChosen hash sig && wanted hash sig)) callable
  isChosen hash sig = not (isOptimization hash sig) && mayChoose sig
  isView hash sig = any (Set.member sig) (Map.lookup hash viewsOf)
  viewsOf = Map.fromList
    [ (contract.runtimeCodehash, Set.fromList [ signatureOf m | m <- Map.elems contract.abiMap, m.mutability `elem` [View, Pure] ])
    | contract <- contracts ]
  -- Tests of another mode, which is on by default in Medusa: fuzzing/utils/fuzz_method_utils.go:14-29, :66-70
  isOptimization hash sig = any (Set.member sig) (Map.lookup hash optimizationsOf)
  optimizationsOf = Map.fromList
    [ (contract.runtimeCodehash, Set.fromList
        [ signatureOf m | m <- Map.elems contract.abiMap
        , "optimize_" `T.isPrefixOf` m.name, null m.inputs, (snd <$> m.output) == [AbiIntType 256] ])
    | contract <- contracts ]
  isProperty hash sig = hash == mainContract.runtimeCodehash && Set.member sig properties
  -- fuzzing/utils/fuzz_method_utils.go:33-49, with the prefix that its users set
  properties = Set.intersection listed $ Set.fromList
    [ signatureOf m | isAssertionMode testMode, m <- Map.elems mainContract.abiMap
    , "invariant_" `T.isPrefixOf` m.name, null m.inputs, (snd <$> m.output) == [AbiBoolType] ]

-- | By this a function is known, not by its selector: hevm's is wrong when an
-- argument is a struct.
signatureOf :: Method -> SolSignature
signatureOf method = (method.name, snd <$> method.inputs)

-- | This function is used to filter the lists of function names according to the supplied
-- contract name (if any) and returns a list of hashes
filterResults :: Maybe ContractName -> Map ContractName [FunctionName] -> [FunctionSelector]
filterResults (Just contractName) rs =
  case Map.lookup contractName rs of
    Nothing -> filterResults Nothing rs
    Just sig -> hashSig <$> sig
filterResults Nothing rs = hashSig <$> (concat . Map.elems) rs

filterFallbacks
  :: [ContractName]
  -> [ContractName]
  -> [SolcContract]
  -> SignatureMap
  -> SignatureMap
filterFallbacks la lb contracts = Map.mapWithKey f
  where
    f k ss | k `elem` keysToIgnore = ss
    f _ ss = NE.fromList $ case NE.filter (/= fallback) ss of
                []  -> [fallback] -- No other alternative
                ss' -> ss'
    keysToIgnore = concatMap contractNameToCodehashes (la ++ lb)
    contractNameToCodehashes name = map (.runtimeCodehash) $ filter (\c -> last (T.splitOn ":" c.contractName) == name) contracts

prepareHashMaps
  :: [FunctionSelector]
  -> [FunctionSelector]
  -> SignatureMap
  -> (SignatureMap, Maybe SignatureMap)
prepareHashMaps [] _  m = (m, Nothing) -- No constant functions detected
prepareHashMaps cs as m =
  let
    (hm, lm) =
      ( Map.unionWith NEE.union (filterHashMap not cs m) (filterHashMap id as m)
      , filterHashMap id cs m )
  in
    if | Map.size hm > 0  && Map.size lm > 0  -> (hm, Just lm) -- Usual case
       | Map.size hm > 0  && Map.size lm == 0 -> (hm, Nothing) -- No low-priority functions detected
       | Map.size hm == 0 && Map.size lm > 0  -> (m,  Nothing) -- No high-priority functions detected
       | otherwise                        -> error "Error processing function hashmaps"
  where
    filterHashMap f xs =
      Map.mapMaybe (NE.nonEmpty . NE.filter (\s -> f $ (hashSig . encodeSig $ s) `elem` xs))

mkLargeAbiInt :: Int -> AbiValue
mkLargeAbiInt i = AbiInt i $ 2 ^ (i - 1) - 1

mkLargeAbiUInt :: Int -> AbiValue
mkLargeAbiUInt i = AbiUInt i $ 2 ^ i - 1

mkSmallAbiInt :: Int -> AbiValue
mkSmallAbiInt i = AbiInt i $ -(2 ^ (i - 1))

timeConstants :: Set AbiValue
timeConstants = Set.fromList $ concatMap dec [initialTimestamp, initialBlockNumber]
  where dec i = let l f = f <$> commonTypeSizes <*> fmap fromIntegral [i-1..i+1] in
                catMaybes (l mkValidAbiInt ++ l mkValidAbiUInt)

extremeConstants :: Set AbiValue
extremeConstants =
  Set.unions $
    (\i -> Set.fromList [mkSmallAbiInt i, mkLargeAbiInt i, mkLargeAbiUInt i]) <$> commonTypeSizes

returnTypes :: [SolcContract] -> Text -> Maybe AbiType
returnTypes cs t = do
  method <- find ((== t) . (.name)) $ concatMap (toList . (.abiMap)) cs
  (_, abiType) <- listToMaybe method.output
  pure abiType
