{-# LANGUAGE RecordWildCards #-}

module Echidna.Output.JSON where

import Data.Aeson hiding (Error)
import Data.ByteString.Lazy qualified as L
import Data.IORef (readIORef)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Text
import Data.Vector.Unboxed qualified as VU
import Numeric (showHex)

import EVM.Dapp (DappInfo)

import Echidna.ABI (ppAbiValue, GenDict(..))
import Echidna.Encoding (hexText)
import Echidna.Events (Events, extractEvents)
import Echidna.HevmQueue (unsureTests)
import Echidna.Types.Campaign (WorkerState(..))
import Echidna.Types.Config (Env(..))
import Echidna.Types.Coverage (CoverageInfo, mergeCoverageMaps)
import Echidna.Types.HevmQueue (HevmQueue(..), ShrinkSummary(..))
import Echidna.Types.Test (EchidnaTest(..))
import Echidna.Types.Test qualified as T
import Echidna.Types.Tx (Tx(..), TxCall(..), TxResult)
import Echidna.UI.Report (countUnconfirmed)

data Campaign = Campaign
  { _success :: Bool
  , _error :: Maybe String
  , _tests :: [Test]
  , seed :: Int
  , coverage :: Map String [CoverageInfo]
  , restarts :: Int
    -- ^ How often workers were started again after a crash
  , unconfirmed :: Int
    -- ^ How often the engines did not agree, see 'countUnconfirmed'
  , shrinkSummary :: Maybe ShrinkSummary
    -- ^ Nothing when the deadline has cut no sequence short. Left out then
  , pendingConfirmations :: Int
    -- ^ Failures that hevm has not looked at. Left out when it is 0
  }

instance ToJSON Campaign where
  toJSON Campaign{..} = object $
    [ "success" .= _success
    , "error" .= _error
    , "tests" .= _tests
    , "seed" .= seed
    , "coverage" .= coverage
    , "restarts" .= restarts
    , "unconfirmed" .= unconfirmed
    ] <> cut <> [ "pendingConfirmations" .= pendingConfirmations | pendingConfirmations > 0 ]
    where
    cut = case shrinkSummary of
      Just summary | summary.timedOut ->
        [ "shrinkTimedOut" .= True, "shortened" .= summary.shortened, "failedTotal" .= summary.total ]
      _ -> []

data Test = Test
  { contract :: Text
  , name :: Text
  , status :: TestStatus
  , _error :: Maybe String
  , reason :: Maybe TxResult
  , events :: Events
  , testType :: TestType
  , transactions :: Maybe [Transaction]
  }

instance ToJSON Test where
  toJSON Test{..} = object
    [ "contract" .= contract
    , "name" .= name
    , "status" .= status
    , "error" .= _error
    , "reason" .= reason
    , "events" .= events
    , "type" .= testType
    , "transactions" .= transactions
    ]

data TestType = Property | Assertion

instance ToJSON TestType where
  toJSON Property = "property"
  toJSON Assertion = "assertion"

data TestStatus = Fuzzing | Shrinking | Solved | Verified | Passed | Error

instance ToJSON TestStatus where
  toJSON Fuzzing = "fuzzing"
  toJSON Verified = "verified"
  toJSON Shrinking = "shrinking"
  toJSON Solved = "solved"
  toJSON Passed = "passed"
  toJSON Error = "error"


data Transaction = Transaction
  { contract :: Text
  , function :: Text
  , arguments :: Maybe [String]
  , gas :: String
  , gasprice :: String
  , value :: String
  }

instance ToJSON Transaction where
  toJSON Transaction{..} = object
    [ "contract" .= contract
    , "function" .= function
    , "arguments" .= arguments
    , "gas" .= gas
    , "gasprice" .= gasprice
    , "value" .= value
    ]

encodeCampaign
  :: Env
  -> Int -- ^ Restarts of all workers
  -> [WorkerState]
  -> IO L.ByteString
encodeCampaign env restarts workerStates = do
  tests <- traverse readIORef env.testRefs
  frozenCov <- mergeCoverageMaps env.dapp env.coverageRefInit env.coverageRefRuntime
  unconfirmed <- countUnconfirmed env
  shrinkSummary <- maybe (pure Nothing) (readIORef . (.shrinkSummary)) env.hevmQueue
  pendingConfirmations <- Prelude.length <$> unsureTests env
  -- TODO: this is ugly, refactor seed to live in Env
  let workerSeed [] = 0
      workerSeed (state:_) = state.genDict.defSeed
  let seed = workerSeed workerStates
  pure $ encode Campaign
    { _success = True
    , _error = Nothing
    , _tests = mapTest env.dapp <$> tests
    , seed = seed
    , coverage = Map.mapKeys (("0x" ++) . (`showHex` "")) $ VU.toList <$> frozenCov
    , restarts = restarts
    , unconfirmed = unconfirmed
    , shrinkSummary = shrinkSummary
    , pendingConfirmations = pendingConfirmations
    }

mapTest :: DappInfo -> EchidnaTest -> Test
mapTest dappInfo test =
  let (status, transactions, err) = mapTestState test.state test.reproducer
  in Test
    { contract = "" -- TODO add when mapping is available https://github.com/crytic/echidna/issues/415
    , name = "name" -- TODO add a proper name here
    , status = status
    , _error = err
    , reason = mapReason test.state
    , events = maybe [] (extractEvents False dappInfo) test.vm
    , testType = Property
    , transactions = transactions
    }
  where
  mapTestState T.Open _ = (Fuzzing, Nothing, Nothing)
  mapTestState T.Passed _ = (Passed, Nothing, Nothing)
  mapTestState T.Solved txs = (Solved, Just $ mapTx <$> txs, Nothing)
  mapTestState T.Unsolvable _ = (Verified, Nothing, Nothing)
  mapTestState (T.Large _) txs = (Shrinking, Just $ mapTx <$> txs, Nothing)
  mapTestState (T.Failed e) _ = (Error, Nothing, Just $ Prelude.show e) -- TODO add (show e)

  -- The reason a test failed is only meaningful for falsified tests.
  mapReason T.Solved    = Just test.result
  mapReason (T.Large _) = Just test.result
  mapReason _           = Nothing

  mapTx tx =
    let (function, args) = mapCall tx.call
    in Transaction
      { contract = "" -- TODO add when mapping is available https://github.com/crytic/echidna/issues/415
      , function = function
      , arguments = args
      , gas = Prelude.show tx.gas
      , gasprice = Prelude.show tx.gasprice
      , value = Prelude.show tx.value
      }

  mapCall = \case
    SolCreate _          -> ("<CREATE>", Nothing)
    SolCall (name, args) -> (name, Just $ ppAbiValue mempty <$> args)
    NoCall               -> ("*wait*", Nothing)
    SolCalldata x        -> (hexText x, Nothing)
