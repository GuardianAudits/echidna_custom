module Tests.Config (configTests) where

import Control.Monad (void)
import Data.ByteString.Char8 qualified as BS8
import Data.Function ((&))
import Data.Maybe (isNothing)
import Data.Yaml qualified as Y
import Optics.Core (sans)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, assertBool, assertEqual, assertFailure)

import Echidna.Config (defaultConfig, parseConfig)
import Echidna.Types.Campaign (CampaignConf(..), defaultLogicalCoverageMaxReasons, defaultLogicalCoverageTopN)
import Echidna.Types.Config (EConfigWithUsage(..), EConfig(..), MCPConf(..), MCPTransport(..), defaultMCPConf, validateMCPConf)
import Echidna.Types.Tx (TxConf(..))
import Echidna.Types.Worker (WorkerEvent(..))
import Echidna.Worker (ppWorkerEvent)

configTests :: TestTree
configTests = testGroup "Configuration tests" $
  [ testCase file . void $ parseConfig file | file <- files ] ++
  [ testCase "parse \"coverage: true\"" $ do
      config <- (.econfig) <$> parseConfig "coverage/test.yaml"
      assertBool "" config.campaignConf.coverageEnabled
  , testCase "coverage enabled by default" $
      assertBool "" defaultConfig.campaignConf.coverageEnabled
  , testCase "logicalCoverage enabled by default" $
      assertBool "" defaultConfig.campaignConf.logicalCoverage
  , testCase "logicalCoverageTopN defaults to 10" $
      assertEqual "" defaultLogicalCoverageTopN defaultConfig.campaignConf.logicalCoverageTopN
  , testCase "logicalCoverageMaxReasons defaults to 10" $
      assertEqual "" defaultLogicalCoverageMaxReasons defaultConfig.campaignConf.logicalCoverageMaxReasons
  , testCase "parse logicalCoverage keys" $ do
      let yaml = BS8.pack $ unlines
            [ "logicalCoverage: false"
            , "logicalCoverageTopN: 3"
            , "logicalCoverageMaxReasons: 7"
            ]
      case Y.decodeEither' yaml of
        Right (c :: EConfigWithUsage) -> do
          let cc = c.econfig.campaignConf
          assertEqual "logicalCoverage" False cc.logicalCoverage
          assertEqual "logicalCoverageTopN" 3 cc.logicalCoverageTopN
          assertEqual "logicalCoverageMaxReasons" 7 cc.logicalCoverageMaxReasons
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testCase "edge coverage enabled by default" $
      assertBool "" defaultConfig.campaignConf.coverageEdges
  , testCase "New coverage log keeps its fields in place and appends edges" $ do
      let line edges foundHow = ppWorkerEvent NewCoverage { points = 120, numCodehashes = 4, edges, corpusSize = 7, transactions = [], foundHow }
      assertEqual "without edges" "New coverage: 120 instr, 4 contracts, 7 seqs in corpus (init)" (line 0 Nothing)
      assertEqual "with edges" "New coverage: 120 instr, 4 contracts, 7 seqs in corpus (init), 35 edges" (line 35 Nothing)
      assertEqual "with kinds" "New coverage: 120 instr, 4 contracts, 7 seqs in corpus (init), 35 edges (foundry worker, new sequence)" $
        line 35 (Just "foundry worker, new sequence")
  , testCase "parse corpusDir" $ do
      config <- (.econfig) <$> parseConfig "research/bran_bar.yaml"
      assertBool "" $ config.campaignConf.corpusDir == Just "corpus"
  , testCase "parse coverageDir" $ do
      config <- (.econfig) <$> parseConfig "basic/coverage-test.yaml"
      assertBool "" $ config.campaignConf.coverageDir == Just "coverage-reports"
  , testCase "corpusDir and coverageDir independent" $ do
      config <- (.econfig) <$> parseConfig "basic/coverage-test.yaml"
      assertBool "corpusDir should be set" $ config.campaignConf.corpusDir == Just "corpus-data"
      assertBool "coverageDir should be set" $ config.campaignConf.coverageDir == Just "coverage-reports"
  , testCase "coverageDir fallback to corpusDir" $ do
      config <- (.econfig) <$> parseConfig "basic/corpus-fallback-test.yaml"
      assertBool "corpusDir should be set" $ config.campaignConf.corpusDir == Just "test-corpus"
      assertBool "coverageDir should not be set" $ isNothing (config.campaignConf.coverageDir)
  , testCase "corpusDir defaults to Nothing" $
      assertBool "" $ isNothing (defaultConfig.campaignConf.corpusDir)
  , testCase "coverageDir defaults to Nothing" $
      assertBool "" $ isNothing (defaultConfig.campaignConf.coverageDir)
  , testCase "parse mcp bounds" $ do
      let yaml = BS8.pack $ unlines
            [ "mcp:"
            , "  enabled: true"
            , "  maxEvents: 11"
            , "  maxReverts: 12"
            , "  maxTxs: 13"
            , "  maxReproducerArtifacts: 14"
            , "  maxReproducerTxs: 15"
            , "  reproducerEventsLimit: 16"
            , "  reproducerResultTTLMinutes: 17"
            , "  includeCallData: true"
            , "  maxReproducerJsonBytes: 18"
            , "  maxRequestBytes: 19"
            ]
      case Y.decodeEither' yaml of
        Right (c :: EConfigWithUsage) -> do
          let mcpConf = c.econfig.mcpConf
          assertBool "mcp should be enabled" mcpConf.enabled
          assertEqual "maxEvents" 11 mcpConf.maxEvents
          assertEqual "maxReverts" 12 mcpConf.maxReverts
          assertEqual "maxTxs" 13 mcpConf.maxTxs
          assertEqual "maxReproducerArtifacts" 14 mcpConf.maxReproducerArtifacts
          assertEqual "maxReproducerTxs" 15 mcpConf.maxReproducerTxs
          assertEqual "reproducerEventsLimit" 16 mcpConf.reproducerEventsLimit
          assertEqual "reproducerResultTTLMinutes" 17 mcpConf.reproducerResultTTLMinutes
          assertBool "includeCallData should be enabled" mcpConf.includeCallData
          assertEqual "maxReproducerJsonBytes" 18 mcpConf.maxReproducerJsonBytes
          assertEqual "maxRequestBytes" 19 mcpConf.maxRequestBytes
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testCase "parse mcp maxReproducers alias" $ do
      let yaml = BS8.pack $ unlines
            [ "mcp:"
            , "  maxReproducers: 21"
            ]
      case Y.decodeEither' yaml of
        Right (c :: EConfigWithUsage) ->
          assertEqual "maxReproducers" 21 c.econfig.mcpConf.maxReproducerArtifacts
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testCase "parse RPC fallbacks" $ do
      let yaml = BS8.pack $ unlines
            [ "rpcUrl: https://primary.example"
            , "fallbackRpcUrl: https://fallback-one.example"
            , "fallbackRpcUrls:"
            , "  - https://fallback-two.example"
            , "rpcUrls:"
            , "  - https://fallback-three.example"
            ]
      case Y.decodeEither' yaml of
        Right (c :: EConfigWithUsage) -> do
          assertEqual "rpcUrl" (Just "https://primary.example") c.econfig.rpcUrl
          assertEqual "fallbackRpcUrls"
            [ "https://fallback-three.example"
            , "https://fallback-one.example"
            , "https://fallback-two.example"
            ]
            c.econfig.fallbackRpcUrls
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testCase "parse rpcUrls without rpcUrl" $ do
      let yaml = BS8.pack $ unlines
            [ "rpcUrls:"
            , "  - https://primary.example"
            , "  - https://fallback.example"
            ]
      case Y.decodeEither' yaml of
        Right (c :: EConfigWithUsage) -> do
          assertEqual "rpcUrl" (Just "https://primary.example") c.econfig.rpcUrl
          assertEqual "fallbackRpcUrls" ["https://fallback.example"] c.econfig.fallbackRpcUrls
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
  , testCase "reject enabled unsupported mcp transports" $ do
      case validateMCPConf defaultMCPConf { enabled = True, transport = MCPUnix } of
        Left _ -> pure ()
        Right _ -> assertFailure "expected enabled mcp.transport=unix to be rejected"
      case validateMCPConf defaultMCPConf { enabled = True, transport = MCPStdio } of
        Left _ -> pure ()
        Right _ -> assertFailure "expected enabled mcp.transport=stdio to be rejected"
  , testCase "allow unsupported mcp transport while mcp is disabled" $
      case validateMCPConf defaultMCPConf { enabled = False, transport = MCPUnix } of
        Right _ -> pure ()
        Left e -> assertFailure $ "unexpected validation error: " <> e
  , testCase "default.yaml" $ do
      EConfigWithUsage _ bad unset <- parseConfig "basic/default.yaml"
      assertBool ("unused options: " ++ show bad) $ null bad
      let unset' = unset & sans "seed"
            & sans "engine"
            & sans "logicalCoverage"
            & sans "logicalCoverageTopN"
            & sans "logicalCoverageMaxReasons"
            & sans "logicalCoverageMaxSamples"
            & sans "logicalCoverageMaxDepth"
      assertBool ("unset options: " ++ show unset') $ null unset'
  , testCase "W256 decoding" $ do
      let maxW256  = "0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff"
          overW256 = "0xffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff0"
      case Y.decodeEither' ("maxGasprice: " <> maxW256) of
        Right (c :: EConfigWithUsage) | c.econfig.txConf.maxGasprice == maxBound -> pure ()
        Right _ -> assertFailure "wrong value decoded"
        Left e -> assertFailure $ "unexpected decoding error: " <> show e
      case Y.decodeEither' ("maxGasprice: " <> overW256) of
        Right (_ :: EConfigWithUsage) -> assertFailure "should not decode"
        Left _ -> pure ()
  ]
  where files = ["basic/config.yaml", "basic/default.yaml", "basic/coverage-test.yaml", "basic/corpus-fallback-test.yaml"]
