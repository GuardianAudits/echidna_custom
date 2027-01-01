import System.Directory (withCurrentDirectory)
import Test.Tasty (defaultMain, testGroup)
import Tests.ABIv2 (abiv2Tests)
import Tests.Assertion (assertionTests)
import Tests.Atomic (atomicTests)
import Tests.Cheat (cheatTests)
import Tests.Cluster (clusterTests)
import Tests.Compile (compilationTests)
import Tests.Config (configTests)
import Tests.Cores (coreTests)
import Tests.Corpus (corpusTests)
import Tests.Literals (literalTests)
import Tests.Coverage (coverageTests)
import Tests.Dictionary (dictionaryTests)
import Tests.Encoding (encodingJSONTests)
import Tests.Engines (engineTests)
import Tests.Feedback (feedbackTests)
import Tests.Foundry (foundryTests)
import Tests.HitCounts (hitCountTests)
import Tests.FoundryTestGen (foundryTestGenTests)
import Tests.FoundryWorkers (foundryWorkerTests)
import Tests.Integration (integrationTests)
import Tests.Launch (launchTests)
import Tests.LogicalCoverage (logicalCoverageTests)
import Tests.MCPParse (mcpParseTests)
import Tests.Minimize (minimizeTests)
import Tests.Onchain (onchainTests)
import Tests.Optimization (optimizationTests)
import Tests.Overflow (overflowTests)
import Tests.Diagnostics (diagnosticsTests)
import Tests.Research (researchTests)
import Tests.Sample (sampleTests)
import Tests.SavedState (savedStateTests)
import Tests.Seed (seedTests)
import Tests.Shorten (shortenTests)
import Tests.SourceMapping (sourceMappingTests)
import Tests.StoredNumbers (storedNumbersTests)
import Tests.StoredNumbersIntegration (storedNumbersIntegrationTests)
import Tests.Supervision (supervisionTests)
import Tests.Symbolic (symbolicTests)
import Tests.Values (valuesTests)

main :: IO ()
main = withCurrentDirectory "./tests/solidity" . defaultMain $
         testGroup "Echidna"
           [ atomicTests
           , hitCountTests
           , corpusTests
           , savedStateTests
           , feedbackTests
           , storedNumbersTests
           , storedNumbersIntegrationTests
           , configTests
           , compilationTests
           , seedTests
           , shortenTests
           , integrationTests
           , valuesTests
           , coreTests
           , foundryWorkerTests
           , literalTests
           , coverageTests
           , logicalCoverageTests
           , sourceMappingTests
           , abiv2Tests
           , assertionTests
           , overflowTests
           , optimizationTests
           , researchTests
           , foundryTests
           , dictionaryTests
           , encodingJSONTests
           , minimizeTests
           , onchainTests
           , mcpParseTests
           , sampleTests
           , foundryTestGenTests
           , cheatTests
           , engineTests
           , clusterTests
           , launchTests
           , supervisionTests
           , diagnosticsTests
           , symbolicTests
           ]
