module Echidna.Config where

import Control.Applicative ((<|>))
import Control.Monad (when)
import Control.Monad.State (StateT(..), runStateT, modify')
import Control.Monad.Trans (lift)
import Data.Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (keys)
import Data.Bool (bool)
import Data.ByteString qualified as BS
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Set qualified as Set
import Data.Text (Text, isPrefixOf)
import Data.Yaml qualified as Y

import EVM.Solvers (Solver(..))
import EVM.Types (Addr, VM(..), W256)

import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Mutator.Corpus (defaultMutationConsts)
import Echidna.Test
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Campaign
import Echidna.Types.Config
import Echidna.Types.Core (CoreKind(..), DictionaryLimits(..), FoundryRuns(..), HowMany(..), coreOf, isDeep, isMedusish, nameOf, rulesOf, startsLater, switchesOff)
import Echidna.Types.Coverage (CoverageFileType(..), HitCountsMode(..))
import Echidna.Types.Feedback (EpochRefreshMode(..), FeedbackConf(..), feedbackFromLegacy, parseFeedbackWith)
import Echidna.Types.Solidity
import Echidna.Types.Stored (defaultStoredConf)
import Echidna.Types.Test (TestConf(..))
import Echidna.Types.Tx (TxConf(TxConf), maxGasPerBlock, defaultTimeDelay, defaultBlockDelay)

adjustForVerificationMode :: EConfig -> EConfig
adjustForVerificationMode cfg =
  if isVerificationMode cfg.solConf.testMode then
    cfg { campaignConf = cfg.campaignConf
            { workers = Just 0
            , seqLen = 1
            , symExec = True
            }
        }
  else
    cfg

instance FromJSON EConfig where
  -- retrieve the config from the key usage annotated parse
  parseJSON x = adjustForVerificationMode . (.econfig) <$> parseJSON @EConfigWithUsage x

instance FromJSON EConfigWithUsage where
  -- this runs the parser in a StateT monad which keeps track of the keys
  -- utilized by the config parser
  -- we can then compare the set difference between the keys found in the config
  -- file and the keys used by the parser to compute which keys were set in the
  -- config and not used and which keys were unset in the config and defaulted
  parseJSON o = do
    let v' = case o of
               Object v -> v
               _        -> mempty
    (c, ks) <- runStateT (parser v') $ Set.fromList []
    let found = Set.fromList (keys v')
    pure $ EConfigWithUsage c (found `Set.difference` ks) (ks `Set.difference` found)
    -- this parser runs in StateT and comes equipped with the following
    -- equivalent unary operators:
    -- x .:? k (Parser) <==> x ..:? k (StateT)
    -- x .!= v (Parser) <==> x ..!= v (StateT)
    -- tl;dr use an extra initial . to lift into the StateT parser
    where
    parser v = do
      (primaryRpcUrl, fallbackRpcUrls) <- rpcEndpointsParser
      allEv <- v ..:? "allEvents" ..!= False
      EConfig <$> campaignConfParser allEv
              <*> pure names
              <*> solConfParser
              <*> testConfParser
              <*> txConfParser
              <*> (UIConf <$> v ..:? "timeout" <*> formatParser)
              <*> mcpConfParser
              <*> v ..:? "cluster"
              <*> pure allEv
              <*> pure primaryRpcUrl
              <*> pure fallbackRpcUrls
              <*> v ..:? "rpcBlock"
              <*> v ..:? "etherscanApiKey"
              <*> v ..:? "projectName"
              <*> v ..:? "disableOnchainSources" ..!= False
      where
      useKey k = modify' $ Set.insert k
      x ..:? k = useKey k >> lift (x .:? k)
      x ..!= y = fromMaybe y <$> x
      rpcEndpointsParser = do
        rpcUrl <- v ..:? "rpcUrl"
        rpcUrls <- v ..:? "rpcUrls" ..!= []
        fallbackRpcUrl <- v ..:? "fallbackRpcUrl"
        fallbackRpcUrls <- v ..:? "fallbackRpcUrls" ..!= []
        let primaryRpcUrl = rpcUrl <|> listToMaybe rpcUrls
            rpcUrlsFallbacks = case rpcUrl of
              Just _ -> rpcUrls
              Nothing -> drop 1 rpcUrls
        pure (primaryRpcUrl, rpcUrlsFallbacks <> maybe [] (:[]) fallbackRpcUrl <> fallbackRpcUrls)
      -- Parse as unbounded Integer and see if it fits into W256
      getWord256 k def = do
        value :: Integer <- fromMaybe (fromIntegral (def :: W256)) <$> v ..:? k
        if value > fromIntegral (maxBound :: W256) then
          fail $ show k <> ": value does not fit in 256 bits"
        else
          pure $ fromIntegral value

      txConfParser = TxConf
        <$> v ..:? "propMaxGas" ..!= maxGasPerBlock
        <*> v ..:? "testMaxGas" ..!= maxGasPerBlock
        <*> getWord256 "maxGasprice" 0
        <*> getWord256 "maxTimeDelay" defaultTimeDelay
        <*> getWord256 "maxBlockDelay" defaultBlockDelay
        <*> getWord256 "maxValue" 100000000000000000000 -- 100 eth

      testConfParser = do
        psender <- v ..:? "psender" ..!= defaultPsender
        fprefix <- v ..:? "prefix"  ..!= "echidna_"
        let goal fname = if (fprefix <> "revert_") `isPrefixOf` fname then ResRevert else ResTrue
            classify fname vm = maybe ResOther classifyRes vm.result == goal fname
        pure $ TestConf classify (const psender)

      campaignConfParser allEv = do
        coverageEnabled <- v ..:? "coverage" ..!= True
        engine <- engineParser
        explicitCores <- v ..:? "cores"
        deterministic <- v ..:? "deterministic" ..!= False
        let defaultSotaCores
              | engine /= Hevm && coverageEnabled && not allEv =
                  -- see 'checkDeterministic'
                  [EchidnaDeep, MedusishDeep] <> [ Foundry | not deterministic ]
              | otherwise = []
        testLimit <- v ..:? "testLimit" ..!= defaultTestLimit
        stopOnFail <- v ..:? "stopOnFail" ..!= False
        seqLen <- v ..:? "seqLen" ..!= defaultSequenceLength
        shrinkLimit <- v ..:? "shrinkLimit" ..!= defaultShrinkLimit
        hitCounts <- v ..:? "coverageHitCounts" ..!= HitCountsAuto
        coverageEdges <- v ..:? "coverageEdges" ..!= True
        seed <- v ..:? "seed"
        dictFreq <- v ..:? "dictFreq" ..!= 0.40
        corpusDir <- v ..:? "corpusDir" ..!= Nothing
        coverageDir <- v ..:? "coverageDir" ..!= Nothing
        givenMutConsts <- v ..:? "mutConsts"
        coverageFormats <- v ..:? "coverageFormats" ..!= [Txt,Html,Lcov]
        coverageExcludes <- v ..:? "coverageExcludes" ..!= []
        coverageLineHits <- v ..:? "coverageLineHits" ..!= True
        givenWorkers <- v ..:? "workers"
        when (deterministic && any (/= 1) givenWorkers) $ fail "deterministic: true requires workers: 1 (or unset)"
        serverPort <- v ..:? "server"
        symExec <- v ..:? "symExec" ..!= False
        symExecSMTSolver <- smtSolverParser
        symExecTargets <- v ..:? "symExecTargets" ..!= []
        symExecTimeout <- v ..:? "symExecTimeout" ..!= defaultSymExecTimeout
        symExecNSolvers <- v ..:? "symExecNSolvers" ..!= defaultSymExecNWorkers
        symExecMaxIters <- v ..:? "symExecMaxIters" ..!= defaultSymExecMaxIters
        symExecAskSMTIters <- v ..:? "symExecAskSMTIters" ..!= defaultSymExecAskSMTIters
        symExecMaxExplore <- v ..:? "symExecMaxExplore" ..!= defaultSymExecMaxExplore
        logicalCoverage <- v ..:? "logicalCoverage" ..!= True
        logicalCoverageTopN <- v ..:? "logicalCoverageTopN" ..!= defaultLogicalCoverageTopN
        logicalCoverageMaxReasons <- v ..:? "logicalCoverageMaxReasons" ..!= defaultLogicalCoverageMaxReasons
        logicalCoverageMaxSamples <- v ..:? "logicalCoverageMaxSamples" ..!= defaultLogicalCoverageMaxSamples
        logicalCoverageMaxDepth <- v ..:? "logicalCoverageMaxDepth" ..!= defaultLogicalCoverageMaxDepth
        engineCheck <- v ..:? "engineCheck" ..!= 1000
        medusishRules <- medusishRulesParser
        startsKept <- v ..:? "startsKept" ..!= 256
        fromSetUp <- v ..:? "fromSetUp" ..!= 0.5
        smallSteps <- v ..:? "smallSteps" ..!= True
        knownAddresses <- v ..:? "knownAddresses" ..!= True
        fairCorpus <- v ..:? "fairCorpus" ..!= False
        activeContracts <- v ..:? "activeContracts" ..!= True
        contractInteractions <- v ..:? "contractInteractions" ..!= True
        sourceNumbers <- v ..:? "sourceNumbers"
        foundryCheckInterval <- v ..:? "foundryCheckInterval" ..!= 1
        foundryInvariantReverts <- v ..:? "foundryInvariantReverts" ..!= False
        foundryCallsViews <- v ..:? "foundryCallsViews"
        callTestFunctions <- v ..:? "callTestFunctions" ..!= False
        foundryLiteralsFrom <- v ..:? "foundryLiteralsFrom" ..!= []
        foundrySavedStates <- savedStatesParser
        foundryDictionary <- DictionaryLimits <$> limitOf "Values" <*> limitOf "Addresses" <*> limitOf "Literals"
        foundrySharesFinds <- v ..:? "foundrySharesFinds" ..!= False
        foundryKeepsTimeOfReverts <- v ..:? "foundryKeepsTimeOfReverts" ..!= True
        givenFoundryRuns <- foundryRunsParser
        stored <- v ..:? "stored" ..!= defaultStoredConf
        givenFeedback <- v ..:? "feedback" >>= lift . maybe
          (pure $ feedbackFromLegacy contractInteractions fairCorpus) (parseFeedbackWith contractInteractions fairCorpus)
        shrinkTimeout <- shrinkTimeoutParser
        maxUnexpectedErrors <- v ..:? "maxUnexpectedErrors" ..!= defaultMaxUnexpectedErrors
        unexpectedErrorWindow <- v ..:? "unexpectedErrorWindow" ..!= defaultUnexpectedErrorWindow
        when (unexpectedErrorWindow < 1 || unexpectedErrorWindow > 86400) $
          fail "unexpectedErrorWindow: a number of seconds from 1 to 86400. To never stop, set maxUnexpectedErrors: 0"
        let -- whole runs in Rust are taken when they are faster, which is measured with a clock
            foundryRuns = if deterministic && givenFoundryRuns == WholeRuns then StepByStep else givenFoundryRuns
            feedback
              | deterministic && givenFeedback.epochRefresh /= RefreshOff && isNothing givenFeedback.epochRefreshSeqs =
                  givenFeedback { epochRefreshSeqs = Just defaultDeterministicRefreshSeqs }
              | otherwise = givenFeedback
        -- by their names: the order of so many fields of the same types says nothing
        pure CampaignConf
          { testLimit = testLimit
          , stopOnFail = stopOnFail
          , seqLen = seqLen
          , shrinkLimit = shrinkLimit
          , coverageEnabled = coverageEnabled
          , hitCounts = hitCounts
          , coverageEdges = coverageEdges
          , seed = seed
          , dictFreq = dictFreq
          , corpusDir = corpusDir
          , coverageDir = coverageDir
          , mutConsts = fromMaybe defaultMutationConsts givenMutConsts
          , coverageFormats = coverageFormats
          , coverageExcludes = coverageExcludes
          , coverageLineHits = coverageLineHits
          , workers = if deterministic then Just 1 else givenWorkers
          , serverPort = serverPort
          , symExec = symExec
          , symExecSMTSolver = symExecSMTSolver
          , symExecTargets = symExecTargets
          , symExecTimeout = symExecTimeout
          , symExecNSolvers = symExecNSolvers
          , symExecMaxIters = symExecMaxIters
          , symExecAskSMTIters = symExecAskSMTIters
          , symExecMaxExplore = symExecMaxExplore
          , logicalCoverage = logicalCoverage
          , logicalCoverageTopN = logicalCoverageTopN
          , logicalCoverageMaxReasons = logicalCoverageMaxReasons
          , logicalCoverageMaxSamples = logicalCoverageMaxSamples
          , logicalCoverageMaxDepth = logicalCoverageMaxDepth
          , engine = engine
          , engineCheck = engineCheck
          , cores = fromMaybe defaultSotaCores explicitCores
          , medusishRules = medusishRules
          , startsKept = startsKept
          , fromSetUp = fromSetUp
          , smallSteps = smallSteps
          , knownAddresses = knownAddresses
          , fairCorpus = fairCorpus
          , activeContracts = activeContracts
          , contractInteractions = contractInteractions
          , sourceNumbers = sourceNumbers
          , foundryCheckInterval = foundryCheckInterval
          , foundryInvariantReverts = foundryInvariantReverts
          , foundryCallsViews = foundryCallsViews
          , callTestFunctions = callTestFunctions
          , foundryLiteralsFrom = foundryLiteralsFrom
          , foundrySavedStates = foundrySavedStates
          , foundryDictionary = foundryDictionary
          , foundrySharesFinds = foundrySharesFinds
          , foundryKeepsTimeOfReverts = foundryKeepsTimeOfReverts
          , foundryBatch = Nothing
          , foundryRuns = foundryRuns
          , stored = stored
          , feedback = feedback
          , explicitMutConsts = isJust givenMutConsts
          , shrinkTimeout = shrinkTimeout
          , maxUnexpectedErrors = maxUnexpectedErrors
          , unexpectedErrorWindow = unexpectedErrorWindow
          , deterministic = deterministic
          }
        where
        medusishRulesParser = v ..:? "switchesOff" ..!= [] >>= \off ->
          either fail pure $ switchesOff off (rulesOf Medusish)
        -- forge calls them max_fuzz_dictionary_values and so on, and knows "max" too
        limitOf what = v ..:? key >>= \case
          Nothing -> pure Nothing
          Just (String "max") -> pure $ Just maxBound
          Just other -> lift $ do
            n <- parseJSON other <|> pure 0
            if n >= 1 then pure $ Just n else fail $ Key.toString key <> ": a number from 1, or max"
          where key = "foundryMaxFuzzDictionary" <> what
        savedStatesParser = v ..:? "foundrySavedStates" >>= \case
          Nothing -> pure $ ShareOfWorkers (1 / 2)
          Just (Bool on) -> pure $ if on then ShareOfWorkers 1 else SoManyWorkers 0
          Just (Number n) | n > 0 && n < 1 -> pure $ ShareOfWorkers $ toRational n
          Just other -> lift $ do
            n <- parseJSON other <|> pure (-1)
            if n >= 0 then pure $ SoManyWorkers n else fail "foundrySavedStates: true, false, a number of workers, or a share of them like 0.5"
        foundryRunsParser = v ..:? "foundryRuns" >>= \case
          Nothing                -> pure WholeRuns
          Just ("fast" :: Text)  -> pure WholeRuns
          Just "step"            -> pure StepByStep
          Just "both"            -> pure BothWays
          Just other             -> fail $ "foundryRuns: fast, step or both, not " <> show other
        engineParser = v ..:? "engine" >>= \case
          Nothing                -> pure $ if Evm2.available then FastEvm else Hevm
          Just ("hevm" :: String) -> pure Hevm
          Just "evm2"            -> needsEvm2 FastEvm
          Just "compare"         -> needsEvm2 CompareEngines
          Just s                 -> fail $ "Unrecognized engine: " <> s
        needsEvm2 e
          | Evm2.available = pure e
          | otherwise = fail "This Echidna was built without the evm2 engine (cabal flag evm2); use engine: hevm"
        -- null is an answer here, not the same as no key
        shrinkTimeoutParser = do
          useKey "shrinkTimeout"
          given <- lift $ v .:! "shrinkTimeout"
          case given of
            Nothing -> pure defaultShrinkTimeout
            Just (Just seconds)
              | seconds < 0 -> fail "shrinkTimeout: a number of seconds, or 0 or null for no limit"
              | seconds > 0 -> pure $ Just seconds
            Just _ -> pure Nothing
        smtSolverParser = v ..:? "symExecSMTSolver" >>= \case
          Just ("z3" :: String)  -> pure Z3
          Just "cvc5"            -> pure CVC5
          Just "bitwuzla"        -> pure Bitwuzla
          Just s                 -> fail $ "Unrecognized SMT solver: " <> s
          Nothing                -> pure Bitwuzla

      mcpConfParser = v ..:? "mcp" >>= \case
        Nothing -> pure defaultMCPConf
        Just (Object mcpObj) -> lift $
          MCPConf
            <$> mcpObj .:? "enabled" .!= defaultMCPConf.enabled
            <*> mcpObj .:? "transport" .!= defaultMCPConf.transport
            <*> mcpObj .:? "host" .!= defaultMCPConf.host
            <*> mcpObj .:? "port" .!= defaultMCPConf.port
            <*> mcpObj .:? "socketPath" .!= defaultMCPConf.socketPath
            <*> mcpObj .:? "maxEvents" .!= defaultMCPConf.maxEvents
            <*> mcpObj .:? "maxReverts" .!= defaultMCPConf.maxReverts
            <*> mcpObj .:? "maxTxs" .!= defaultMCPConf.maxTxs
            <*> ( ((<|>) <$> mcpObj .:? "maxReproducers"
                         <*> ((<|>) <$> mcpObj .:? "reproducerArtifactsLimit"
                                   <*> mcpObj .:? "maxReproducerArtifacts"))
                  .!= defaultMCPConf.maxReproducerArtifacts
                )
            <*> mcpObj .:? "maxReproducerTxs" .!= defaultMCPConf.maxReproducerTxs
            <*> mcpObj .:? "reproducerEventsLimit" .!= defaultMCPConf.reproducerEventsLimit
            <*> mcpObj .:? "reproducerResultTTLMinutes" .!= defaultMCPConf.reproducerResultTTLMinutes
            <*> mcpObj .:? "includeCallData" .!= defaultMCPConf.includeCallData
            <*> mcpObj .:? "maxReproducerJsonBytes" .!= defaultMCPConf.maxReproducerJsonBytes
            <*> mcpObj .:? "maxRequestBytes" .!= defaultMCPConf.maxRequestBytes
        Just _ -> fail "mcp must be an object"

      solConfParser = SolConf
        <$> v ..:? "contractAddr"    ..!= defaultContractAddr
        <*> v ..:? "deployer"        ..!= defaultDeployerAddr
        <*> v ..:? "sender"          ..!= Set.fromList [0x10000, 0x20000, defaultDeployerAddr]
        <*> v ..:? "balanceAddr"     ..!= 0xffffffff
        <*> v ..:? "balanceContract" ..!= 0
        <*> v ..:? "codeSize"        ..!= 0xffffffff
        <*> v ..:? "prefix"          ..!= "echidna_"
        <*> v ..:? "disableSlither"  ..!= False
        <*> v ..:? "cryticArgs"      ..!= []
        <*> v ..:? "solcArgs"        ..!= ""
        <*> v ..:? "solcLibs"        ..!= []
        <*> v ..:? "quiet"           ..!= False
        <*> v ..:? "deployContracts" ..!= []
        <*> v ..:? "deployBytecodes" ..!= []
        <*> ((<|>) <$> v ..:? "allContracts"
                   -- TODO: keep compatible with the old name for a while
                   <*> lift (v .:? "multi-abi")) ..!= False
        <*> mode
        <*> v ..:? "testDestruction" ..!= False
        <*> v ..:? "allowFFI"        ..!= False
        <*> fnFilter
        where
        mode = v ..:? "testMode" >>= \case
          Just s  -> pure $ validateTestMode s
          Nothing -> pure "property"
        fnFilter = bool Whitelist Blacklist <$> v ..:? "filterBlacklist" ..!= True
                                            <*> v ..:? "filterFunctions" ..!= []

      names :: Names
      names Sender = (" from: " ++) . show
      names _      = const ""

      formatParser = fromMaybe Interactive <$> (v ..:? "format" >>= \case
        Just ("text" :: String) -> pure . Just . NonInteractive $ Text
        Just "json"             -> pure . Just . NonInteractive $ JSON
        Just "none"             -> pure . Just . NonInteractive $ None
        Nothing -> pure Nothing
        _ -> fail "Unrecognized format type (should be text, json, or none)")

-- | What would make two campaigns with the same seed differ, if a 'deterministic' one has it. It
-- is for the whole config at the end: the command line and the environment change much of this
-- after the file was read.
checkDeterministic :: EConfig -> Either String ()
checkDeterministic cfg
  | not conf.deterministic = Right ()
  | any (/= 1) conf.workers = requires "workers: 1 (or unset)"
  | conf.symExec = requires "symExec: false"
  -- how long their runs in Rust take decides what they do next
  | Foundry `elem` conf.cores = requires "cores without foundry"
  | isJust cfg.uiConf.maxTime = requires "no timeout, end it with testLimit"
  | isJust cfg.clusterConf = requires "no cluster"
  | cfg.mcpConf.enabled = requires "mcp.enabled: false"
  | isJust cfg.rpcUrl && isNothing cfg.rpcBlock = requires "rpcBlock with an rpcUrl"
  | otherwise = Right ()
  where
    conf = cfg.campaignConf
    requires what = Left $ "deterministic: true requires " <> what

-- | What the kinds of workers of a campaign do not work with, if it has it.
checkCores :: EConfig -> Either String ()
checkCores cfg
  -- hevm would take too long for their sequences, and says nothing of the steps of Medusa
  | kind : _ <- filter (/= Echidna) conf.cores, conf.engine == Hevm = Left $ nameOf kind <> " workers need engine: evm2"
  -- Without coverage nothing is kept. A core also learns from what evm2 sees
  | kind : _ <- filter startsLater conf.cores, not conf.coverageEnabled = Left $ nameOf kind <> " workers need coverage: true"
  | any isDeep conf.cores, conf.startsKept < 1 = Left "startsKept: a number from 1"
  | conf.fromSetUp < 0 || conf.fromSetUp > 1 = Left "fromSetUp: a number from 0 to 1"
  | kind : _ <- filter isMedusish conf.cores, cfg.allEvents = Left $ nameOf kind <> " workers need allEvents: false, with it every call runs in hevm"
  | kind : _ <- filter isMedusish conf.cores, noEchidna = Left $ needsEchidna $ nameOf kind
  | Foundry `notElem` conf.cores = Right ()
  | cfg.allEvents = Left "foundry workers need allEvents: false, with it every call runs in hevm"
  | noEchidna = Left $ needsEchidna "foundry"
  | otherwise = Right ()
  where
    conf = cfg.campaignConf
    noEchidna = isJust cfg.clusterConf && all (\kind -> isMedusish kind || kind == Foundry) kinds
    needsEchidna kind = "a shard with " <> kind <> " workers needs an echidna worker too, to replay what other shards found"
    kinds = coreOf conf.cores <$> [0 .. getNFuzzWorkers conf - 1]

-- | Default address for the property test sender.
defaultPsender :: Addr
defaultPsender = 0x10000

-- | The default config used by Echidna (see the 'FromJSON' instance for values used).
defaultConfig :: EConfig
defaultConfig = either (error "Config parser got messed up :(") id $ Y.decodeEither' ""

-- | Try to parse an Echidna config file, throw an error if we can't.
parseConfig :: FilePath -> IO EConfigWithUsage
parseConfig f = BS.readFile f >>= Y.decodeThrow
