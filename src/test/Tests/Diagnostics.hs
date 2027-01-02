-- | What Echidna says about itself while it runs: errors that nobody expected, waits for an
-- RPC, and lines of the log that come as events. None of it needs a compiler or evm2.
module Tests.Diagnostics (diagnosticsTests) where

import Control.Concurrent.STM (TChan, atomically, modifyTVar', readTVarIO, tryReadTChan)
import Control.Exception (AsyncException(..), ErrorCall(..), IOException, SomeException, throwIO, toException, try)
import Control.Monad (forM_)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Sequence ((|>))
import Data.Word (Word64)
import Data.Yaml qualified as Y
import System.Directory (listDirectory)
import System.FilePath (takeExtension)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Common (emptyEnv, testConfig)
import Echidna.Config (defaultConfig, parseConfig)
import Echidna.Errors
import Echidna.Evm2 (Evm2Error(..), newEvm2)
import Echidna.Shorten (runWaiting)
import Echidna.Types.Campaign (CampaignConf(..), defaultMaxUnexpectedErrors)
import Echidna.Types.Config (EConfig(..), EConfigWithUsage(..), Env(..))
import Echidna.Types.Errors (ErrorState(..), noErrors)
import Echidna.Types.HevmQueue (HevmQueue(..), newHevmQueue)
import Echidna.Types.Worker (CampaignEvent(..))
import Echidna.UI.Report (ppRpcWaits)
import Echidna.Unconfirmed (Dispute(..), Run(..), keep)
import Echidna.Worker (subscribeEvents)

diagnosticsTests :: TestTree
diagnosticsTests = testGroup "Diagnostics"
  [ testGroup "errors that nobody expected"
      [ testCase "the class is the name of the type" $ do
          failedRead <- try (throwIO $ userError "no such file") >>= \case
            Left e -> pure (e :: IOException)
            Right () -> assertFailure "nothing was thrown"
          classifyException (toException failedRead) @?= "IOException"
          classifyException (toException $ ErrorCall "a text that is different each time") @?= "ErrorCall"
          classifyException (toException Evm2DeadMachine) @?= "Evm2Error"

      , testCase "they are counted by class, and together they reach the limit" $ do
          (env, reasons, _) <- withClock $ \conf -> conf { maxUnexpectedErrors = 3 }
          forM_ [(anError, 0), (toException $ userError "another class", 0), (anError, 1), (anError, 2)] $ \(e, aborts) -> do
            noteUnexpectedError env "a test" e
            length <$> readIORef reasons >>= (@?= aborts)
          errors <- readIORef env.unexpectedErrors
          (errors.byClass, errors.total) @?= (Map.fromList [("ErrorCall", 3), ("IOException", 1)], 4)

      , testCase "the log has the first ones, and at the limit the campaign ends" $ do
          (env, reasons, _) <- withClock id
          events <- subscribeEvents env
          forM_ [2 .. defaultMaxUnexpectedErrors] $ \_ -> noteUnexpectedError env "a test" anError
          said <- drain events
          [ text | Failure text <- said ] @?=
            [ "a test (ErrorCall): first line", "a test (ErrorCall): first line", "a test (ErrorCall): first line"
            , "a test (ErrorCall): first line (10 times)" ]
          readIORef reasons >>= (@?= [])
          -- this one and all that come right after it, and the caller goes on
          forM_ [defaultMaxUnexpectedErrors, defaultMaxUnexpectedErrors + 1] $ \n -> do
            noteUnexpectedError env "a test" anError
            why <- take 1 <$> readIORef reasons
            why @?= ["too many unexpected errors (50 within 60 seconds, " <> show n <> " in all, last: ErrorCall)"]
          errorSummary env >>= (@?= [("ErrorCall", defaultMaxUnexpectedErrors + 1)])

      , testCase "errors that come now and then never end the campaign" $ do
          (env, reasons, pass) <- withClock $ \conf -> conf { maxUnexpectedErrors = 5, unexpectedErrorWindow = 12 }
          -- of five in a row the first is as old as the window when the last one comes
          forM_ [1 .. 100 :: Int] $ \_ -> noteUnexpectedError env "a test" anError >> pass 3
          readIORef reasons >>= (@?= [])
          errors <- readIORef env.unexpectedErrors
          -- only the times of the last ones are kept
          (errors.total, length errors.recent) @?= (100, 5)
          ppUnexpectedErrors env >>= (@?= ["Unexpected errors: ErrorCall (100)"])

      , testCase "the same number in a short time ends it, whatever came before" $ do
          (env, reasons, pass) <- withClock $ \conf -> conf { maxUnexpectedErrors = 5, unexpectedErrorWindow = 12 }
          forM_ [1 .. 20 :: Int] $ \_ -> noteUnexpectedError env "a test" anError >> pass 12
          -- four, and a fifth one second before the first of them is too old
          forM_ [3, 3, 3, 2] $ \seconds -> noteUnexpectedError env "a test" anError >> pass seconds
          readIORef reasons >>= (@?= [])
          noteUnexpectedError env "a test" anError
          readIORef reasons >>= (@?= ["too many unexpected errors (5 within 12 seconds, 25 in all, last: ErrorCall)"])

      , testCase "maxUnexpectedErrors: 0 only tells and counts them" $
          forM_ [0, -1] $ \maxUnexpectedErrors -> do
            (env, reasons, _) <- withClock $ \conf -> conf { maxUnexpectedErrors }
            events <- subscribeEvents env
            forM_ [1 .. 120 :: Int] $ \_ -> noteUnexpectedError env "a test" anError
            readIORef reasons >>= (@?= [])
            said <- drain events
            length [ () | Failure _ <- said ] @?= 5
            length . (.recent) <$> readIORef env.unexpectedErrors >>= (@?= 0)
            ppUnexpectedErrors env >>= (@?= ["Unexpected errors: ErrorCall (120)"])
            ppErrorCount env >>= (@?= ", unexpected errors: 120")

      , testCase "in a deterministic campaign the limit is a count without a clock" $ do
          (env, reasons, pass) <- withClock $ \conf -> conf { maxUnexpectedErrors = 5, unexpectedErrorWindow = 10, deterministic = True }
          forM_ [1 .. 4 :: Int] $ \_ -> noteUnexpectedError env "a test" anError >> pass 30
          readIORef reasons >>= (@?= [])
          noteUnexpectedError env "a test" anError
          readIORef reasons >>= (@?= ["too many unexpected errors (5 in all, last: ErrorCall)"])
          (env0, reasons0, _) <- withClock $ \conf -> conf { maxUnexpectedErrors = 0, deterministic = True }
          forM_ [1 .. 10 :: Int] $ \_ -> noteUnexpectedError env0 "a test" anError
          readIORef reasons0 >>= (@?= [])

      , testCase "the limit and the window in the config" $ do
          let limits :: CampaignConf -> (Int, Int)
              limits conf = (conf.maxUnexpectedErrors, conf.unexpectedErrorWindow)
              limitsOf yaml = either (Left . show) (Right . limits . (.campaignConf)) (Y.decodeEither' yaml :: Either Y.ParseException EConfig)
          forM_ [ ("", (50, 60)), ("maxUnexpectedErrors: 7", (7, 60)), ("unexpectedErrorWindow: 3600", (50, 3600))
                , ("maxUnexpectedErrors: 0\nunexpectedErrorWindow: 1", (0, 1)), ("maxUnexpectedErrors: -1", (-1, 60))
                , ("unexpectedErrorWindow: 86400", (50, 86400)) ] $ \(yaml, wanted) ->
            limitsOf yaml @?= Right wanted
          forM_ ["unexpectedErrorWindow: 0", "unexpectedErrorWindow: -5", "unexpectedErrorWindow: 86401"] $ \yaml -> case limitsOf yaml of
            Left why -> assertBool why $ "unexpectedErrorWindow: a number of seconds from 1 to 86400" `isInfixOf` why
            Right other -> assertFailure $ "it was taken: " <> show other
          file <- (.econfig.campaignConf) <$> parseConfig "basic/default.yaml"
          limits file @?= limits defaultConfig.campaignConf

      , testCase "what ends a thread from outside goes on and is not counted" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          try (noteUnexpectedError env "a test" $ toException ThreadKilled) >>= (@?= Left ThreadKilled)
          readIORef env.unexpectedErrors >>= (@?= noErrors)
          length <$> drain events >>= (@?= 0)

      , testCase "an error of evm2 goes on to where a worker gets a new machine, and is not counted" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          try (noteUnexpectedError env "a test" $ toException Evm2DeadMachine) >>= (@?= Left Evm2DeadMachine)
          readIORef env.unexpectedErrors >>= (@?= noErrors)
          length <$> drain events >>= (@?= 0)

      , testCase "a thread that confirms failures goes on after both kinds of errors" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          queue <- newHevmQueue
          forM_ [toException Evm2DeadMachine, anError] $ \e -> do
            atomically $ modifyTVar' queue.waiting (|> throwIO e)
            runWaiting env queue >>= (@?= True)
          -- neither comes again
          length <$> readTVarIO queue.waiting >>= (@?= 0)
          errorSummary env >>= (@?= [("ErrorCall", 1)])
          said <- drain events
          [ text | Failure text <- said ] @?=
            [ "hevm confirmation failed: Evm2DeadMachine"
            , "hevm confirmation failed (ErrorCall): first line" ]

      , testCase "the addresses of the RPCs stay out of the log" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          let withRpc = env { cfg = env.cfg { rpcUrl = Just "https://rpc.example/v2/s3cretkey" } } :: Env
          noteUnexpectedError withRpc "a test" $ toException $ ErrorCall "no route to https://rpc.example/v2/s3cretkey"
          said <- drain events
          [ text | Failure text <- said ] @?= ["a test (ErrorCall): no route to <rpc>"]

      , testCase "the report has a line about them, if there were any" $ do
          env <- emptyEnv testConfig
          ppUnexpectedErrors env >>= (@?= [])
          ppErrorCount env >>= (@?= "")
          writeIORef env.unexpectedErrors noErrors { byClass = Map.fromList [("ErrorCall", 1), ("Evm2Error", 2), ("IOException", 12)], total = 15 }
          errorSummary env >>= (@?= [("IOException", 12), ("Evm2Error", 2), ("ErrorCall", 1)])
          ppUnexpectedErrors env >>= (@?= ["Unexpected errors: IOException (12), Evm2Error (2), ErrorCall (1)"])
      ]

  , testCase "each campaign counts its own waits for an RPC" $ do
      one <- emptyEnv testConfig
      other <- emptyEnv testConfig
      modifyIORef' one.rpcWaits (+ 2)
      ppRpcWaits one >>= (@?= ", waits because no RPC answered: 2")
      readIORef other.rpcWaits >>= (@?= 0)
      ppRpcWaits other >>= (@?= "")

  , testCase "that a disagreement was kept is an event" $ withSystemTempDirectory "diagnostics" $ \dir -> do
      env <- emptyEnv (testConfig { campaignConf = testConfig.campaignConf { corpusDir = Just dir } } :: EConfig)
      events <- subscribeEvents env
      -- only its counters are used
      evm2 <- newEvm2 1
      -- a test that fails before any call, so neither engine has to run
      keep env evm2 Dispute
        { cause = "a cause", says = [], vm0 = error "not used", txs = []
        , hevm = Run { ends = [], stop = Nothing }, fast = Just Run { ends = [], stop = Nothing } }
      said <- drain events
      case [ text | ServerLog text <- said ] of
        [text] -> do
          assertBool text $ "evm2: a cause, kept: " `isPrefixOf` text
          assertBool text $ dir `isInfixOf` text
        texts -> assertFailure $ "not one event: " <> show texts
      map takeExtension <$> listDirectory (dir <> "/unconfirmed") >>= (@?= [".md"])
  ]
  where
  anError :: SomeException
  anError = toException $ ErrorCall "first line\nsecond line"

-- | A campaign without contracts with these settings, the reasons for which it was ended, the
-- last one first, and what lets so many seconds pass. No test waits for a clock.
withClock :: (CampaignConf -> CampaignConf) -> IO (Env, IORef [String], Word64 -> IO ())
withClock change = do
  env <- emptyEnv (testConfig { campaignConf = change testConfig.campaignConf } :: EConfig)
  nowRef <- newIORef 1_000_000_000_000
  reasons <- newIORef []
  writeIORef env.abortCampaign $ \why -> modifyIORef' reasons (why :)
  pure (env { errorClock = readIORef nowRef } :: Env, reasons, \seconds -> modifyIORef' nowRef (+ seconds * 1_000_000_000))

-- | What is in this channel, without the times.
drain :: TChan (time, CampaignEvent) -> IO [CampaignEvent]
drain channel = atomically (tryReadTChan channel) >>= \case
  Nothing -> pure []
  Just (_, event) -> (event :) <$> drain channel
