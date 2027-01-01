-- | The evm2 engine next to hevm. Empty in a build without the engine.
module Tests.Engines (engineTests) where

import Control.Concurrent.MVar (readMVar, withMVar)
import Control.Concurrent.STM (readTVarIO)
import Control.Exception (displayException, try)
import Control.Monad (forM, forM_, unless, void, when)
import Control.Monad.State.Strict (evalStateT)
import Data.Aeson (FromJSON(..), eitherDecodeFileStrict, withObject, (.:))
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as BS16
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty(..))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (catMaybes, listToMaybe)
import Data.Primitive.PrimArray (readPrimArray)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Vector qualified as V
import Data.Vector.Unboxed qualified as VU
import Data.Word (Word64)
import Foreign (nullPtr, peekArray)
import System.Directory (copyFile, createDirectoryIfMissing, doesDirectoryExist, listDirectory)
import System.FilePath (dropExtension, takeDirectory, takeExtension, (</>), (<.>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import EVM.ABI (AbiValue(..))
import EVM.Dapp (DappInfo(..))
import EVM.Solidity (CodeType)
import EVM.Types (Addr, W256)

import Common (overrideQuiet, passed, runContract, runContractOn, solcV, solved, testConfig, testContractNamed, withSolcVersion)
import Echidna (loadInitialCorpus, prepareContract)
import Echidna.Config (parseConfig)
import Echidna.Coverage.HitCounts (HitCountSnapshot(..), snapshotHitCounts)
import Echidna.Evm2 (Evm2Error(..), MissingKey(..), NoAnswer(..), askAll, callEvm2, checkAnswer, checkStatus, evm2Selftest, replayEvm2, resetWorkerMachine, slotWritesBy, slotWritesWithPrevBy, touchedBy, untilKnown, workerOf, writtenBy)
import Echidna.Evm2.Foreign qualified as Evm2
import Echidna.Evm2.Protocol (wireVersion)
import Echidna.Evm2.Words (bytes, newWordBuf, withWords, withWordsIn)
import Echidna.Evm2.Words qualified as Words
import Echidna.Solidity (compileContracts)
import Echidna.Types.Campaign (CampaignConf(..), WorkerState)
import Echidna.Types.Cluster (BreakCollector(..), BreakReport(..), KnownBreak(..))
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Corpus (corpusEntries)
import Echidna.Types.Coverage (CovEntry(..))
import Echidna.Types.Engine (Engine(..))
import Echidna.Types.Evm2 (Evm2(..), Shared(..), Worker(..))
import Echidna.Types.Solidity (SolConf(..))
import Echidna.Types.Test (EchidnaTest(..), TestValue(..), didFail, isOptimizationTest)
import Echidna.Types.Tx (Tx, TxResult(..), basicTx, getResult)
import Echidna.Types.Worker (WorkerType(..))

engineTests :: TestTree
engineTests = testGroup "Engine Tests" $
  [ testCase "bytes and reusable WordBuf match withWords across growth and large requests" $ do
      let refBytes bs = (fromIntegral (BS.length bs) :) . go bs
            where
            go rest | BS.null rest = id
                    | otherwise = (BS.foldr' (\b w -> w * 256 + fromIntegral b) 0 (BS.take 8 rest) :) . go (BS.drop 8 rest)
      forM_ [0 .. 40] $ \n -> do
        let bs = BS.pack [ fromIntegral ((i * 37 + n * 13) `mod` 256) | i <- [0 .. n - 1] ]
        bytes bs [] @?= refBytes bs []
      buf <- newWordBuf
      let readWords f ws = f ws $ \p n -> peekArray (fromIntegral n) p
      -- small, growth past initial 256, large past 512 KB cap (65536 words), then small again
      forM_ [0, 1, 7, 255, 256, 257, 1000, 70000, 13] $ \k -> do
        let ws :: [Word64] -> [Word64]
            ws = ([ fromIntegral i * 0x0102030405060708 | i <- [1 .. k] ] ++)
        expected <- readWords withWords ws
        actual <- readWords (withWordsIn buf) ws
        actual @?= expected
  -- evm2/src/tests.rs reads the same file. Who changes it raises the version on both sides
  , testCase "golden wire vectors match Rust FFI encoding in both directions" $ do
      file <- readFile "basic/evm2-wire-golden.txt"
      let vectors :: Map String [Word64]
          vectors = Map.fromList [ (name, read <$> values) | line <- lines file, not ("#" `isPrefixOf` line), name : values <- [words line] ]
          golden :: (Eq a, Show a) => String -> (a -> Words.Words) -> Words.Reader a -> a -> IO ()
          golden name write get value = do
            expected <- maybe (assertFailure $ name <> " is not in the file") pure $ Map.lookup name vectors
            (name, write value []) @?= (name, expected)
            -- and it takes no word of what stands behind
            back <- withWords ((expected ++) . (0xfeed :)) $ \p _ -> evalStateT ((,) <$> get <*> Words.word64) p
            back @?= (value, 0xfeed)
      Map.lookup "version" vectors @?= Just [wireVersion]
      golden "u256_zero" Words.num Words.getNum 0
      golden "u256_one" Words.num Words.getNum 1
      golden "u256_pattern" Words.num Words.getNum 0x0102030405060708111213141516171821222324252627283132333435363738
      golden "addr_default" Words.address Words.getAddress 0x00a329c0648769a73afac7f9381e08fb43dbea72
      golden "bytes_empty" Words.bytes Words.getBytes ""
      golden "bytes_4" Words.bytes Words.getBytes "\xde\xad\xbe\xef"
      golden "bytes_9" Words.bytes Words.getBytes "\x01\x02\x03\x04\x05\x06\x07\x08\x09"
      -- there is none that nobody looks at
      Map.keys vectors @?= List.sort ["version", "u256_zero", "u256_one", "u256_pattern", "addr_default", "bytes_empty", "bytes_4", "bytes_9"]
      when Evm2.available $ Evm2.c_wireVersion >>= (@?= wireVersion)
  ] <> if not Evm2.available then [] else
  [ run "both engines on every call" "basic/Engines.sol" "Engines" "basic/engines-compare.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      , ("nested calls cost different gas", fmap not . noted "gas differs from hevm: deep")
      , ("nested calls cost different gas", fmap not . noted "gas differs from hevm: rec")
      ]
  , run "stores at accounts without code, both engines" "basic/engines-stores.sol" "Stores" "basic/engines-stores.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "recorded storage accesses, both engines" "basic/engines-record.sol" "Record" "basic/engines-record.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "calls with a gas price, both engines" "basic/engines-gasprice.sol" "GasPrice" "basic/engines-gasprice.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "checks by cheatcode, both engines" "basic/engines-asserts.sol" "Asserts" "basic/engines-asserts.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , run "checks with a message, both engines" "basic/engines-asserts-text.sol" "AssertsWithText" "basic/engines-asserts.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , testCase "a check that fails is reported, and one that holds goes on" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
      conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/checks.yaml"
      forM_ [Hevm, FastEvm] $ \engine -> do
        (env, _) <- runContract "basic/checks.sol" (Just "Checks") conf { campaignConf = conf.campaignConf { engine } } FuzzWorker
        names <- map (takeWhile (/= '"') . drop 2 . fst) <$> failed env
        (show engine, length (filter ("fails" `isPrefixOf`) names), "all_hold" `elem` names, "hold" `elem` names) @?= (show engine, 56, True, False)
  , run "the clock by cheatcode, both engines" "basic/engines-clock.sol" "Clock" "basic/engines-clock.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      , ("a wrong time", passed "time")
      , ("a wrong block", passed "number")
      , ("the time was never read", solved "readTime")
      , ("the block was never read", solved "readNumber")
      ]
  , run "property tests, both engines" "basic/engines-properties.sol" "Props" "basic/engines-properties.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      , ("echidna_small did not fail", solved "echidna_small")
      , ("a property test left something behind", passed "echidna_writes")
      ]
  , run "property tests in evm2" "basic/engines-properties.sol" "Props" "basic/engines-properties-evm2.yaml"
      [ ("echidna_small did not fail", solved "echidna_small")
      , ("hevm does not confirm it", fmap not . noted "does not confirm")
      , ("a sequence differs in hevm", fmap not . noted "DIFFERENT")
      , ("a property test left something behind", passed "echidna_writes")
      , ("a write stayed", passed "echidna_gas")
      , ("time went back", passed "echidna_time")
      , ("a property that has to revert did not", passed "echidna_revert_always")
      ]
  , run "sequences of evm2 run in hevm as well" "basic/Engines.sol" "Engines" "basic/engines-check.yaml"
      [ ("no sequence was checked", noted "checked in hevm, same")
      , ("hevm ends a sequence differently", fmap not . noted "DIFFERENT")
      ]
  , run "failures need hevm too" "basic/engines-failures.sol" "Failures" "basic/engines-failures.yaml"
      [ ("a failure of both engines was not found", solved "real")
      , ("a failure in a call that reverts was not found", solved "realRevert")
      , ("a failure that hevm does not have was reported", passed "evm2Only")
      , ("hevm was not asked", noted "hevm does not confirm the failure")
      , ("the difference did not show in a checked sequence", noted "checked in hevm, DIFFERENT")
      ]
  , testGroup "what hevm does not confirm is kept"
      [ unconfirmed "assertion test" "assertion" id [[call "real" 1, call0 "evm2Only", call "real" 2], [call "real" 1, call0 "evm2Only"], [call "real" 3], [call0 "keep"]] $ \env folder -> do
          -- One file for each test that looks for assertions, also when the
          -- sequence comes twice. The real failure is not there.
          kept <- keptIn folder
          (fst <$> kept) @?= replicate 2 [call "real" 1, call0 "evm2Only"]
          let note = concat [ text | (_, text) <- kept, "failure of (\"evm2Only\",[])" `isInfixOf` text ]
          has note [ "evm2: value False, reason: only evm2 sees this", "hevm: value True"
                   , "differently: call 2, evm2Only", "events: 1 / 0", "engine: evm2", "rpcBlock: none"]
          assertBool "the test failed" =<< passed "evm2Only" (env, error "not used")
          assertBool "the real failure is missing" =<< solved "real" (env, error "not used")
          -- not loaded at the next start, only from the folder coverage
          length <$> loadInitialCorpus env >>= (@?= 0)
          copyFolder folder (takeDirectory folder </> "coverage")
          again <- loadInitialCorpus env
          (compared, _) <- replay env.cfg { campaignConf = env.cfg.campaignConf { engine = CompareEngines, corpusDir = Nothing } } . catMaybes =<< mapM snd again
          assertBool "compare does not show it" =<< noted "DIFFERENT: evm2Only" (compared, error "not used")
      , unconfirmed "state of a property test" "property" id [[call "real" 1, call0 "keep"]] $ \env folder -> do
          [(txs, note)] <- keptIn folder
          txs @?= [call "real" 1, call0 "keep"]
          has note ["failure of \"echidna_left\"", "evm2: value False", "hevm: value True", "differently: call 2, keep", "slots [0x1] of 1"]
          assertBool "the test failed" =<< passed "echidna_left" (env, error "not used")
      , unconfirmed "only the answer of a property test" "property" id [[call "real" 6]] $ \_ folder -> do
          [(txs, note)] <- keptIn folder
          txs @?= [call "real" 6]
          has note ["failure of \"echidna_asks\"", "no call ends differently"]
      , unconfirmedOn "FromStart" "property test before any call" "property" id [[call "real" 1], [call "real" 2]] $ \env folder -> do
          -- it fails again after the calls, which are files of their own
          notes <- notesWithoutCalls folder
          length notes @?= 1
          has (concat notes) ["failure of \"echidna_start\"", "0 calls", "evm2: value False", "hevm: value True", "There is no file with calls"]
          failed env >>= (@?= [("\"echidna_never\"", Nothing)])
      , unconfirmedOn "BestFromStart" "optimization test before any call" "optimization" id [[call "real" 1]] $ \env folder -> do
          notes <- notesWithoutCalls folder
          length notes @?= 1
          has (concat notes) ["failure of \"echidna_opt_start\"", "0 calls", "evm2: value 9", "hevm: value 5"]
          best <- mapM readIORef env.testRefs
          Map.fromList [ (show t.testType, t.value) | t <- best, isOptimizationTest t ]
            @?= Map.fromList [("\"echidna_opt_start\"", IntValue 5), ("\"echidna_opt_same\"", IntValue 7), ("\"echidna_opt_more\"", IntValue 1)]
      , unconfirmedOn "BestFromStart" "a value that only gets better in hevm" "optimization" id [[call "real" 1, call "real" 2, call "real" 4]] $ \env folder -> do
          files <- listDirectory folder
          notes <- mapM (readFile . (folder </>)) [ f | f <- files, takeExtension f == ".md" ]
          [ take 1 (lines note) | note <- notes, "hevm fails" `isPrefixOf` note ] @?= [["hevm fails, evm2 does not: \"echidna_opt_more\" after call 3"]]
          best <- mapM readIORef env.testRefs
          [ t.value | t <- best, show t.testType == "\"echidna_opt_more\"" ] @?= [IntValue 4]
      , unconfirmed "check of whole sequences" "assertion" (\c -> c { engineCheck = 1 }) [[call "real" 1, call0 "keep", call "real" 2], [call "real" 1]] $ \_ folder -> do
          [(txs, note)] <- keptIn folder
          txs @?= [call "real" 1, call0 "keep", call "real" 2]
          has note ["a sequence of evm2 ends differently in hevm", "3 calls", "differently: call 2, keep"]
      , unconfirmed "a failure that only hevm sees" "assertion" (\c -> c { engineCheck = 1 }) [[call "real" 1, call0 "hevmOnly", call "real" 2], [call "real" 1]] $ \env folder -> do
          [(txs, note)] <- keptIn folder
          txs @?= [call "real" 1, call0 "hevmOnly", call "real" 2]
          take 1 (lines note) @?= ["hevm fails, evm2 does not: \"AssertionFailed(..)\" after call 2, (\"hevmOnly\",[]) after call 2"]
          has note ["3 calls", "differently: call 2, hevmOnly", "events: 0 / 1"]
          failed env >>= (@?= [("(\"hevmOnly\",[])", Just (call0 "hevmOnly")), ("\"AssertionFailed(..)\"", Just (call0 "hevmOnly"))])
      , unconfirmedOn "Stops" "a property that only hevm sees fail" "property" (\c -> c { engineCheck = 1 }) [[call "real" 1, call0 "keep", call "real" 4]] $ \env folder -> do
          kept <- keptIn folder
          assertBool "no note about it" $ any (("hevm fails, evm2 does not: \"echidna_zero\"" `isInfixOf`) . snd) kept
          failed env >>= (@?= [("\"echidna_zero\"", Just (call "real" 4))])
      , unconfirmedOn "Stops" "only hevm's answer to a property is another" "property" (\c -> c { engineCheck = 1 }) [[call "real" 4, call "real" 1]] $ \env folder -> do
          [(txs, note)] <- keptIn folder
          txs @?= [call "real" 4, call "real" 1]
          take 1 (lines note) @?= ["hevm fails, evm2 does not: \"echidna_zero\" after call 1"]
          has note ["no call ends differently"]
          failed env >>= (@?= [("\"echidna_zero\"", Just (call "real" 4))])
      , unconfirmedOn "Stops" "the same after a failure that only evm2 sees" "property" (\c -> c { engineCheck = 1 }) [[call "real" 6, call "real" 4]] $ \env _ ->
          failed env >>= (@?= [("\"echidna_zero\"", Just (call "real" 4))])
      , unconfirmed "a break that only hevm sees" "shard" (\c -> c { engineCheck = 1 }) [[call "real" 1, call0 "hevmOnly"]] $ \env folder -> do
          kept <- keptIn folder
          assertBool "no note about it" $ any (("hevm fails, evm2 does not: " `isPrefixOf`) . snd) kept
          reported <- traverse (readTVarIO . (.known)) env.breakCollector
          (map (.report.handler) . Map.elems <$> reported) @?= Just ["hevmOnly()"]
      , unconfirmed "a failure of hevm beside one of evm2" "assertion" id [[call0 "evm2Only", call0 "hevmOnly"]] $ \env folder -> do
          kept <- keptIn folder
          length [ () | (_, note) <- kept, "hevm fails, evm2 does not: " `isPrefixOf` note ] @?= 1
          failed env >>= (@?= [("(\"hevmOnly\",[])", Just (call0 "hevmOnly")), ("\"AssertionFailed(..)\"", Just (call0 "hevmOnly"))])
      , unconfirmed "two sequences with one cause" "property" id [[call "real" 6], [call "real" 1, call "real" 6]] $ \_ folder -> do
          kept <- keptIn folder
          List.sortOn length (fst <$> kept) @?= [[call "real" 6], [call "real" 1, call "real" 6]]
      , unconfirmed "a failure that stays is written once in a sequence" "property" id [[call0 "keep", call "real" 1, call "real" 2], [call "real" 2, call0 "keep", call "real" 1]] $ \env folder -> do
          kept <- keptIn folder
          List.sortOn length (fst <$> kept) @?= [[call0 "keep"], [call "real" 2, call0 "keep"]]
          -- but hevm is asked each time
          times <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
          Map.lookup "evm2: hevm does not confirm the failure of \"echidna_left\"" times @?= Just 5
      , unconfirmedOn "Stops" "another failure of the same test is written too" "assertion" id [[call0 "twice", call0 "twice", call0 "twice"]] $ \_ folder -> do
          kept <- keptIn folder
          let notes = [ (length txs, note) | (txs, note) <- kept, "failure of (\"twice\"" `isInfixOf` note ]
          List.sort (map fst notes) @?= [1, 2]
          has (concatMap snd notes) ["reason: the first", "reason: the second"]
      , unconfirmedOn "Stops" "a break with another reason in hevm" "shard" id [[call0 "both"]] $ \env folder -> do
          kept <- keptIn folder
          let note = concat [ text | (_, text) <- kept, "break in both()" `isInfixOf` text ]
          take 1 (lines note) @?= ["the break in both() fails in hevm for another reason"]
          has note ["evm2: reason: reason in evm2", "hevm: reason: reason in hevm"]
          reported <- traverse (readTVarIO . (.known)) env.breakCollector
          (map (.report.handler) . Map.elems <$> reported) @?= Just ["both()"]
      , unconfirmed "break of a shard" "shard" id [[call "real" 1, call0 "evm2Only"], [call "real" 3]] $ \env folder -> do
          -- the shard's collector and the two tests
          kept <- keptIn folder
          (fst <$> kept) @?= replicate 3 [call "real" 1, call0 "evm2Only"]
          assertBool "no note about the break" $ any (("does not confirm the break in evm2Only()" `isInfixOf`) . snd) kept
          reported <- traverse (readTVarIO . (.known)) env.breakCollector
          (map (.report.handler) . Map.elems <$> reported) @?= Just ["real(uint256)"]
      , unconfirmed "nothing with hevm" "assertion" (\c -> c { engine = Hevm }) [[call "real" 1, call0 "evm2Only"], [call0 "hevmOnly"]] $ \_ folder ->
          doesDirectoryExist folder >>= (@?= False)
      , testCase "hevm stops in the sequence" $ withSolcVersion (Just (>= solcV (0,8,25))) $ withSystemTempDirectory "unconfirmed" $ \dir -> do
          conf <- failuresConf "assertion"
          result <- replayOn "Stops" (conf { campaignConf = conf.campaignConf { corpusDir = Just dir } } :: EConfig) [[call0 "keep", call0 "boom"], [call "real" 3]]
          note <- concatMap snd <$> keptIn (dir </> "unconfirmed")
          has note ["does not confirm the failure of (\"boom\"", "hevm: stopped at call 2, boom: ", "differently: call 1, keep"]
          assertBool "the failure was reported" =<< passed "boom" result
          assertBool "the worker did not go on" =<< solved "real" result
      , testCase "without a corpus folder it is printed" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
          conf <- failuresConf "assertion"
          (env, _) <- replay conf [[call "real" 1, call0 "evm2Only"], [call "real" 1, call0 "evm2Only"]]
          -- once for each of the two tests, although the sequence came twice
          times <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
          Map.elems (Map.filterWithKey (\what _ -> "printed above" `isInfixOf` what) times) @?= [2]
      ]
  , sameInBoth "hit counts, hevm and evm2 the same" "basic/engines-counts.sol" "Counts" $ \_ counts ->
      assertBool "nothing was in a failed call" $ any (VU.any (> 0) . snd) counts
  , sameInBoth "hit counts of calls that run out of gas" "basic/engines-counts-gas.sol" "CountsGas" $ \_ _ -> pure ()
  , sameInBoth "inner calls that stop inside a block" "basic/engines-counts-stops.sol" "Stops" $ \twice counts -> do
      assertBool "nothing was in a failed call" $ any (VU.any (> 0) . snd) counts
      assertBool "no call had to run twice" $ twice > 0
  , testCase "clones with data are one contract for each implementation" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
      conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/engines-counts.yaml"
      forM_ [Hevm, FastEvm] $ \engine -> do
        let with = conf { campaignConf = conf.campaignConf { engine, testLimit = 300 } } :: EConfig
        (env, _) <- runContract "basic/engines-clones.sol" (Just "Clones") with FuzzWorker
        -- the clones are the only code that the build does not know: two
        -- implementations, whatever the data and however many clones
        forM_ [("runtime", env.coverageRefRuntime), ("creation", env.coverageRefInit)] $ \(kind, ref) -> do
          unknown <- Map.filterWithKey (\key _ -> key `Map.notMember` env.dapp.solcByHash) <$> readIORef ref
          (show engine, kind :: String, Map.size unknown, (.len) <$> Map.elems unknown)
            @?= (show engine, kind, 2, if kind == "runtime" then [55, 55] else [65, 65])
  , testCase "a contract is one contract with all its constructor arguments" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
      conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/engines-counts.yaml"
      forM_ [Hevm, FastEvm] $ \engine -> do
        let with = conf { campaignConf = conf.campaignConf { engine, testLimit = 300 } } :: EConfig
        (env, _) <- runContract "basic/engines-arguments.sol" (Just "Arguments") with FuzzWorker
        (known, unknown) <- Map.partitionWithKey (\key _ -> key `Map.member` env.dapp.solcByHash) <$> readIORef env.coverageRefInit
        -- the suite and Known; and the two codes without a source, with their
        -- metadata and without the argument
        (show engine, Map.size known, (.len) <$> Map.elems unknown) @?= (show engine, 2, [81, 81])
  , sameInBoth "constructor arguments, hevm and evm2 the same" "basic/engines-arguments.sol" "Arguments" $ \_ _ -> pure ()
  , testCase "known answers of the precompiles that hevm asks evm2 for" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
      known <- either assertFailure pure =<< eitherDecodeFileStrict "basic/precompiles.json"
      conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/engines-compare.yaml"
      let calls = concatMap precompileCalls known
          with engine = conf { campaignConf = conf.campaignConf { engine, testLimit = 0 } } :: EConfig
      List.nub (map (.address) known) @?= [0x0a .. 0x11]
      forM_ [Hevm, CompareEngines] $ \engine -> do
        (env, _) <- runContractOn [("", calls <> [call "all_finished" (fromIntegral $ length calls)])] "basic/precompiles.sol" (Just "Precompiles") (with engine) FuzzWorker
        failures <- failed env
        assertBool (show engine <> ": " <> show failures) $ null failures
        different <- noted "DIFFERENT" (env, error "not used")
        assertBool "the engines differ" $ not different
  , run "constructor arguments, both engines" "basic/engines-arguments.sol" "Arguments" "basic/engines-compare.yaml"
      [ ("no call was compared", noted "calls compared")
      , ("the engines differ", fmap not . noted "DIFFERENT")
      ]
  , testCase "only a call that evm2 ran to its end has written something" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
      conf <- failuresConf "assertion"
      let file = "basic/engines-failures.sol" :| []
          with = conf { campaignConf = conf.campaignConf { engine = FastEvm } } :: EConfig
          target = testConfig.solConf.contractAddr
      build <- compileContracts with.solConf file
      (vm, env, _) <- prepareContract with file build (Just "Failures") 7
      Just evm2 <- pure env.evm2
      let playFrom before tx = callEvm2 env evm2 (workerOf evm2 0) Nothing Nothing (const (pure Nothing)) tx before
          play = playFrom vm
          wrote = (,,) <$> writtenBy evm2 0 <*> touchedBy evm2 0 <*> slotWritesBy evm2 0
          ends how tx = play tx >>= \case
            Right (_, result, _, _) -> getResult result @?= how
            Left why -> assertFailure $ "evm2 did not run the call: " <> why
      -- both write their argument to slot 0, and this one reverts after it
      ends Stop $ call "real" 1
      wrote >>= (@?= ([1], [target], [(target, 0, 1)]))
      ends ErrorRevert $ call "realRevert" 7
      wrote >>= (@?= ([], [], []))
      -- a call that goes to hevm before the machine is asked does not leave those of the one before
      ends Stop $ call "real" 4
      wrote >>= (@?= ([4], [target], [(target, 0, 4)]))
      play (basicTx "real" [AbiUInt 256 1] 0x10000 0x1234 12500000 (0, 0)) >>= \case
        Left _ -> pure ()
        Right _ -> assertFailure "evm2 ran a call of an address without a contract"
      wrote >>= (@?= ([], [], []))
      -- with what the slot held before the call: zero, a number, and that it is cleared
      let writesFrom before tx wanted = playFrom before tx >>= \case
            Right (_, _, after, _) -> after <$ (slotWritesWithPrevBy evm2 0 >>= (@?= wanted))
            Left why -> assertFailure $ "evm2 did not run the call: " <> why
      one <- writesFrom vm (call "real" 1) [(target, 0, 0, 1)]
      five <- writesFrom one (call "real" 5) [(target, 0, 1, 5)]
      writtenBy evm2 0 >>= (@?= [5])
      -- the same number again is no write
      same <- writesFrom five (call "real" 5) []
      cleared <- writesFrom same (call "real" 0) [(target, 0, 5, 0)]
      writtenBy evm2 0 >>= (@?= [])
      slotWritesBy evm2 0 >>= (@?= [(target, 0, 0)])
      void $ writesFrom cleared (call "real" 6) [(target, 0, 0, 6)]
  , testGroup "what the library answers when it cannot go on"
      [ testCase "a panic of the library is caught in this program" $
          evm2Selftest >>= assertBool "the panic was not caught"
      , testCase "each code is an error of its own" $ do
          mapM_ checkAnswer [0 .. 5]
          throws Evm2DeadMachine $ checkAnswer 6
          throws (Evm2ConcurrentUse "evm2: two threads use one machine") $ checkAnswer 7
          checkStatus "evm2_machine_reset" 0
          throws Evm2DeadMachine $ checkStatus "evm2_machine_reset" 6
          throws (Evm2ConcurrentUse "evm2: two threads use one machine in evm2_machine_reset") $ checkStatus "evm2_machine_reset" 7
          throws (Evm2CallFailed "evm2: evm2_learn_slot failed (status 1)") $ checkStatus "evm2_learn_slot" 1
          displayException (Evm2CallFailed "evm2: a text") @?= "evm2: a text"
      , testCase "what is missing twice in a row is not asked for again" $ do
          learned <- newIORef (0 :: Int)
          let slot n = MissingSlot 0x1234 n
              missing key = Left $ Missing key $ modifyIORef' learned (+ 1)
              -- the answers of a machine, one for each time that the call runs
              ask answers = do
                left <- newIORef answers
                writeIORef learned 0
                end <- untilKnown $ readIORef left >>= \case
                  [] -> assertFailure "the call ran once too often"
                  answer : rest -> answer <$ writeIORef left rest
                (,) end <$> readIORef learned
          ask [missing (slot 1), missing (slot 1)] >>= \case
            (Left (Missing key _), times) -> (key, times) @?= (slot 1, 1)
            _ -> assertFailure "it did not stay missing"
          ask [missing (MissingAccount 0x1234), missing (slot 1), missing (slot 2), missing (slot 1), Right ()] >>= \case
            (Right (), times) -> times @?= 4
            _ -> assertFailure "the call did not go on"
      , testCase "a dead machine is an error and not a panic" $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
          conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/engines-compare.yaml"
          let file = "basic/Engines.sol" :| []
              with = conf { campaignConf = conf.campaignConf { engine = FastEvm } } :: EConfig
          build <- compileContracts with.solConf file
          (vm, env, _) <- prepareContract with file build (Just "Engines") 7
          Just evm2 <- pure env.evm2
          Just ref <- pure $ workerOf evm2 0
          let target = testConfig.solConf.contractAddr
              tx = basicTx "plain" [AbiUInt 256 1, AbiUInt 256 2] 0x10000 target 12500000 (0, 0)
              play = callEvm2 env evm2 (Just ref) Nothing Nothing (const (pure Nothing)) tx vm
              works = play >>= either (assertFailure . ("evm2 did not run the call: " <>)) (const $ pure ())
          works
          Just worker <- readIORef ref
          Just shared <- readMVar evm2.shared
          -- The library answers 6 for no machine as for a dead one.
          let dead = worker { machine = nullPtr } :: Worker
              hasState = writeIORef worker.holds $! shared.start
          writeIORef ref $ Just dead
          hasState
          throws Evm2DeadMachine play -- in the call
          throws Evm2DeadMachine play -- in the reset, for now nobody knows its state
          hasState
          throws Evm2DeadMachine $ askAll env evm2 (V.head env.coverageSlots) vm 0x10000 target 12500000 ["1234"]
          notes <- readIORef evm2.notes
          Map.keys (Map.filterWithKey (\what _ -> "panicked" `isInfixOf` what) notes) @?= []
          -- the worker starts again: the dead machine goes, and so does a good one
          resetWorkerMachine env 0
          works
          resetWorkerMachine env 0
          works
          -- a replay has nobody that starts it again
          withMVar evm2.replayer (`writeIORef` Just dead)
          first <- replayEvm2 env evm2 vm tx
          assertBool "a dead machine ran a call" $ null first
          second <- replayEvm2 env evm2 vm tx
          assertBool "the next replay has no new machine" $ not $ null second
          Evm2.c_machineFree worker.machine
      ]
  ]
  where
  throws :: Evm2Error -> IO a -> IO ()
  throws expected act = try act >>= \case
    Left e -> e @?= expected
    Right _ -> assertFailure $ "no error, but it should be: " <> displayException expected
  run name file contract config =
    testContractNamed name file (Just contract) (Just (>= solcV (0,8,25))) (Just config) False FuzzWorker
  call0 name = basicTx name [] 0x10000 testConfig.solConf.contractAddr 12500000 (0, 0)
  call name n = basicTx name [AbiUInt 256 n] 0x10000 testConfig.solConf.contractAddr 12500000 (0, 0)

-- | An answer that a precompile must give: a failure when there is no output.
data KnownAnswer = KnownAnswer
  { address :: Addr
  , input :: ByteString
  , output :: Maybe ByteString
  , gas :: W256
  }

instance FromJSON KnownAnswer where
  parseJSON = withObject "KnownAnswer" $ \o -> KnownAnswer
    <$> (fromIntegral <$> (o .: "address" :: Parser Int))
    <*> (hex <$> o .: "input")
    <*> (fmap hex <$> o .: "output")
    <*> (fromIntegral <$> (o .: "gas" :: Parser Int))
    where hex = either error id . BS16.decode . encodeUtf8

-- | The calls of precompiles.sol that check an answer: with more than enough gas;
-- and when it works, with just enough, with one too few, and with too much room
-- for the output. A call that fails takes all the gas it got.
precompileCalls :: KnownAnswer -> [Tx]
precompileCalls known = case known.output of
  Nothing -> [ask 200000 "" False 200000]
  Just output ->
    [ ask 1000000 output True known.gas
    , ask known.gas output True known.gas
    , ask (known.gas - 1) "" False (known.gas - 1)
    , call "askShort" [AbiAddress known.address, AbiBytesDynamic known.input]
    ]
  where
  ask :: W256 -> ByteString -> Bool -> W256 -> Tx
  ask given output works cost = call "ask"
    [ AbiAddress known.address, number given, AbiBytesDynamic known.input, AbiBool works, AbiBytesDynamic output, number cost ]
  call name args = basicTx name args 0x10000 testConfig.solConf.contractAddr 12500000 (0, 0)
  number = AbiUInt 256 . fromIntegral

-- | The contract with failures that only one engine sees, for one mode of tests.
failuresConf :: String -> IO EConfig
failuresConf mode = do
  conf <- overrideQuiet . (.econfig) <$> parseConfig ("basic/engines-unconfirmed-" <> mode <> ".yaml")
  pure (conf { campaignConf = conf.campaignConf { testLimit = 0, engineCheck = 0 } } :: EConfig)

-- | Run only these sequences.
replay :: EConfig -> [[Tx]] -> IO (Env, WorkerState)
replay = replayOn "Failures"

replayOn :: Text -> EConfig -> [[Tx]] -> IO (Env, WorkerState)
replayOn contract conf txs = runContractOn (map ("",) txs) "basic/engines-failures.sol" (Just contract) conf FuzzWorker

-- | Run these sequences with an empty corpus folder, and look at the folder unconfirmed.
unconfirmed :: String -> String -> (CampaignConf -> CampaignConf) -> [[Tx]] -> (Env -> FilePath -> IO ()) -> TestTree
unconfirmed = unconfirmedOn "Failures"

unconfirmedOn :: Text -> String -> String -> (CampaignConf -> CampaignConf) -> [[Tx]] -> (Env -> FilePath -> IO ()) -> TestTree
unconfirmedOn contract name mode change txs check = testCase name $ withSolcVersion (Just (>= solcV (0,8,25))) $
  withSystemTempDirectory "unconfirmed" $ \dir -> do
    conf <- failuresConf mode
    (env, _) <- replayOn contract (conf { campaignConf = (change conf.campaignConf) { corpusDir = Just dir } } :: EConfig) txs
    check env (dir </> "unconfirmed")

-- | Each sequence in the folder, with its note.
keptIn :: FilePath -> IO [([Tx], String)]
keptIn folder = do
  files <- listDirectory folder
  let names = [ dropExtension f | f <- files, takeExtension f == ".txt" ]
  length files @?= 2 * length names
  forM names $ \name -> do
    txs <- either assertFailure pure =<< eitherDecodeFileStrict (folder </> name <.> "txt")
    (txs,) <$> readFile (folder </> name <.> "md")

-- | The notes that have no sequence beside them.
notesWithoutCalls :: FilePath -> IO [String]
notesWithoutCalls folder = do
  files <- listDirectory folder
  mapM (readFile . (folder </>)) [ f | f <- files, takeExtension f == ".md", (dropExtension f <.> "txt") `notElem` files ]

-- | The failed tests, with the last call of each sequence.
failed :: Env -> IO [(String, Maybe Tx)]
failed env = do
  tests <- mapM readIORef env.testRefs
  pure [ (show t.testType, listToMaybe (reverse t.reproducer)) | t <- tests, didFail t ]

has :: String -> [String] -> IO ()
has note = mapM_ $ \text -> assertBool (show text <> " is not in the note:\n" <> note) $ text `isInfixOf` note

copyFolder :: FilePath -> FilePath -> IO ()
copyFolder from to = do
  createDirectoryIfMissing True to
  listDirectory from >>= mapM_ (\f -> copyFile (from </> f) (to </> f))

-- | For each unit how often every pc ran, and how often in failed calls.
type Counts = Map (CodeType, W256) (VU.Vector Int, VU.Vector Int)

-- | For each unit and pc the call depths it ran at and the results of the
-- calls that ended there, as the coverage has them.
type Marks = Map (Bool, W256) [Int]

-- | Fuzz a little, then run the sequences that were kept in each engine, and
-- nothing else. Both must count every pc as often and mark the same ones, also
-- where an inner call stopped in the middle of a block of code. The check gets
-- the number of calls that evm2 ran twice, and the counts.
sameInBoth :: String -> FilePath -> Text -> (Int -> Counts -> IO ()) -> TestTree
sameInBoth name file contract check = testCase name $ withSolcVersion (Just (>= solcV (0,8,25))) $ do
  conf <- overrideQuiet . (.econfig) <$> parseConfig "basic/engines-counts.yaml"
  let using engine testLimit = conf { campaignConf = conf.campaignConf { engine, testLimit } } :: EConfig
  (found, _) <- runContract file (Just contract) (using Hevm conf.campaignConf.testLimit) FuzzWorker
  corpus <- map (\(_, txs) -> ("", txs)) . corpusEntries <$> readIORef found.corpusRef
  assertBool "no sequence was kept" $ not (null corpus)
  let replayIn engine = do
        (env, _) <- runContractOn corpus file (Just contract) (using engine 0) FuzzWorker
        counts <- snapshotHitCounts env.coverageSlots
        marks <- marksOf env
        notes <- maybe (pure mempty) (readIORef . (.notes)) env.evm2
        pure (fmap (\snap -> (snap.execs, snap.failedExecs)) counts :: Counts, marks, notes)
  (hevm, hevmMarks, _) <- replayIn Hevm
  (evm2, evm2Marks, notes) <- replayIn FastEvm
  let times text = sum $ Map.filterWithKey (\what _ -> text `isInfixOf` what) notes
      differ :: (Ord k, Eq a) => Map k a -> Map k a -> [k]
      differ a b = Map.keys $ Map.filter (\case [x, y] -> x /= y; _ -> True) $ Map.unionWith (++) (pure <$> a) (pure <$> b)
  -- those that end with INVALID at the top go to hevm
  assertBool "evm2 did not run most of the calls" $ 2 * times "given to hevm" < sum (length . snd <$> corpus)
  unless (null $ differ hevm evm2) $ assertFailure $ "different counts: " <> show
    [ (unit, take 8 [ (pc, h, e) | (pc, h, e) <- zip3 [0 :: Int ..] (VU.toList $ at hevm) (VU.toList $ at evm2), h /= e ])
    | unit <- differ hevm evm2, let at counts = maybe mempty fst (Map.lookup unit counts) ]
  unless (null $ differ hevmMarks evm2Marks) $ assertFailure $ "different marks: " <> show
    [ (unit, take 8 [ (i `div` 2, h, e) | (i, h, e) <- zip3 [0 :: Int ..] (at hevmMarks) (at evm2Marks <> repeat 0), h /= e ])
    | unit <- differ hevmMarks evm2Marks, let at marks = Map.findWithDefault (repeat 0) unit marks ]
  check (times "calls run twice") hevm

-- | The marks of the units that have any.
marksOf :: Env -> IO Marks
marksOf env = fmap (Map.filter (any (/= 0)) . Map.unions) $
  forM [(False, env.coverageRefRuntime), (True, env.coverageRefInit)] $ \(creation, ref) -> do
    entries <- readIORef ref
    Map.mapKeys (\key -> (creation, key)) <$> traverse (\entry -> forM [0 .. 2 * entry.len - 1] (readPrimArray entry.bits)) entries

-- | Whether the engine printed a line with this text.
noted :: String -> (Env, WorkerState) -> IO Bool
noted text (env, _) = case env.evm2 of
  Nothing -> pure False
  Just evm2 -> any (text `isInfixOf`) . Map.keys <$> readIORef evm2.notes
