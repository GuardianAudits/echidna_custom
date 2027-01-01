-- | What Echidna says about itself while it runs: errors that nobody expected, waits for an
-- RPC, and lines of the log that come as events. None of it needs a compiler or evm2.
module Tests.Diagnostics (diagnosticsTests) where

import Control.Concurrent.STM (TChan, atomically, modifyTVar', readTVarIO, tryReadTChan)
import Control.Exception (AsyncException(..), ErrorCall(..), IOException, SomeException, throwIO, toException, try)
import Control.Monad (forM, forM_)
import Data.IORef (modifyIORef', newIORef, readIORef, writeIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Sequence ((|>))
import System.Directory (listDirectory)
import System.FilePath (takeExtension)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Common (emptyEnv, testConfig)
import Echidna.Errors
import Echidna.Evm2 (Evm2Error(..), newEvm2)
import Echidna.Shorten (runWaiting)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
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
          counts <- newIORef mempty
          answers <- forM [anError, toException Evm2DeadMachine, anError, anError] $ recordUnexpectedError counts 3
          answers @?= [("ErrorCall", 1, False), ("Evm2Error", 2, False), ("ErrorCall", 3, True), ("ErrorCall", 4, True)]
          readIORef counts >>= (@?= Map.fromList [("ErrorCall", 3), ("Evm2Error", 1)])

      , testCase "the log has the first ones, and at the limit the campaign ends" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          reasons <- newIORef []
          writeIORef env.abortCampaign $ \why -> modifyIORef' reasons (why :)
          forM_ [2 .. maxUnexpectedErrors] $ \_ -> noteUnexpectedError env "a test" anError
          said <- drain events
          [ text | Failure text <- said ] @?=
            [ "a test (ErrorCall): first line", "a test (ErrorCall): first line", "a test (ErrorCall): first line"
            , "a test (ErrorCall): first line (10 times)" ]
          readIORef reasons >>= (@?= [])
          -- this one and all that come later, and the caller goes on
          forM_ [maxUnexpectedErrors, maxUnexpectedErrors + 1] $ \n -> do
            noteUnexpectedError env "a test" anError
            why <- take 1 <$> readIORef reasons
            why @?= ["too many unexpected errors (" <> show n <> ", last: ErrorCall)"]
          errorSummary env >>= (@?= [("ErrorCall", maxUnexpectedErrors + 1)])

      , testCase "what ends a thread from outside goes on and is not counted" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          try (noteUnexpectedError env "a test" $ toException ThreadKilled) >>= (@?= Left ThreadKilled)
          readIORef env.unexpectedErrors >>= (@?= mempty)
          length <$> drain events >>= (@?= 0)

      , testCase "an error of evm2 goes on to where a worker gets a new machine, and is not counted" $ do
          env <- emptyEnv testConfig
          events <- subscribeEvents env
          try (noteUnexpectedError env "a test" $ toException Evm2DeadMachine) >>= (@?= Left Evm2DeadMachine)
          readIORef env.unexpectedErrors >>= (@?= mempty)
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
          writeIORef env.unexpectedErrors $ Map.fromList [("ErrorCall", 1), ("Evm2Error", 2), ("IOException", 12)]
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

-- | What is in this channel, without the times.
drain :: TChan (time, CampaignEvent) -> IO [CampaignEvent]
drain channel = atomically (tryReadTChan channel) >>= \case
  Nothing -> pure []
  Just (_, event) -> (event :) <$> drain channel
