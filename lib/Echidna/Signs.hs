-- | What shows that a call may have failed a test. The runs that a foundry worker
-- plays in Rust are looked at with this list, and only what is on it comes back to
-- be judged here ("Echidna.FoundryRuns"). What an assertion looks like is defined in
-- "Echidna.Test", where 'assertionFailed' uses the same definitions, so there is one rule.
module Echidna.Signs
  ( Signs(..)
  , Question(..)
  , signsOf
  , canSee
  , putSigns
  ) where

import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.IORef (readIORef)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set

import EVM.ABI (Event(..))
import EVM.Dapp (DappInfo(..))
import EVM.Types (Addr, FunctionSelector(..), W256)

import Echidna.ABI (encodeSig, hashSig)
import Echidna.Events (assertionEvents)
import Echidna.Evm2.Words
import Echidna.FoundBy (stillLooks)
import Echidna.HevmQueue (testsWithSecond)
import Echidna.Test (isAnyAssertion, failedOutputs)
import Echidna.Types.Campaign (CampaignConf(..))
import Echidna.Types.Config (EConfig(..), Env(..))
import Echidna.Types.Core (CoreKind(Foundry))
import Echidna.Types.Signature (SolSignature)
import Echidna.Types.Test
import Echidna.Types.Tx (TxConf(..))

data Signs = Signs
  { inAnyCall  :: [W256]
    -- ^ Events, by their first topic, that count whatever function was called
  , inTested   :: [W256]
    -- ^ Those that count in a function with an open test
  , outputs    :: [(Int, ByteString)]
    -- ^ What such a function reverts with when an assertion failed: this, so many bytes from the start
  , notTested  :: [(Addr, FunctionSelector)]
    -- ^ The functions of the worker without an open test
  , questions  :: [Question]
  }

-- | The invariants of one contract that are still open.
data Question = Question
  { sender :: Addr
  , target :: Addr
  , ask    :: [(Bool, ByteString)]
    -- ^ The calldata, and whether any revert is a failure
  }

-- | Whether the list can say what this test looks for. If not, no run may be
-- played in Rust.
canSee :: EchidnaTest -> Bool
canSee test = case test.testType of
  -- one that also fails by a revert is an invariant that has failed, see `askInvariants`
  AssertionTest failsOn _ _ -> failsOn /= OnRevert
  _ -> isAnyAssertion test

-- | The list for these functions, with the tests as they are now. A test that has
-- failed is over, but not when only workers of another kind saw it fail, and not in a
-- cluster: there every failure counts as a break.
signsOf :: Env -> Map.Map (Addr, FunctionSelector) SolSignature -> IO Signs
signsOf env functions = do
  enough <- testsWithSecond env
  let look ref = do
        test <- readIORef ref
        looks <- if isOpen test && ref `notElem` enough then pure True else stillLooks env Foundry ref
        pure (test, looks)
  tests <- forM env.testRefs look
  invariants <- forM env.foundryInvariants $ \(ref, calldata) -> (\(test, looks) -> (test, looks, calldata)) <$> look ref
  let counts open = open || isJust env.breakCollector
      tested = Set.fromList [ (addr, signature) | (EchidnaTest { testType = AssertionTest how signature addr }, open) <- tests, how /= OnRevertOrFalse, counts open ]
      topicsOf names = [ topic | (topic, Event name _ _) <- Map.toList env.dapp.eventMap, name `elem` names ]
  pure Signs
    { inAnyCall = if or [ counts open | (test, open) <- tests, isAnyAssertion test ] then topicsOf (take 1 assertionEvents) else []
    , inTested = topicsOf assertionEvents
    , outputs = failedOutputs
    , notTested = [ place | (place@(addr, _), signature) <- Map.toList functions, Set.notMember (addr, signature) tested ]
    , questions =
        [ Question { sender = env.cfg.testConf.testSender target, target, ask }
        | (target, ask) <- Map.toList $ Map.fromListWith (flip (<>))
            [ (addr, [(env.cfg.campaignConf.foundryInvariantReverts, calldata)])
            | (EchidnaTest { testType = AssertionTest failsOn _ addr }, True, calldata) <- invariants, failsOn /= OnRevert ] ]
    }

putSigns :: Signs -> Words
putSigns signs =
  list num signs.inAnyCall
  . list num signs.inTested
  . list (\(at, text) -> word at . bytes text) signs.outputs
  . list (\(addr, FunctionSelector selector) -> address addr . (fromIntegral selector :)) signs.notTested
  . list question signs.questions
  where
  question q = address q.sender . address q.target . list (\(anyRevert, calldata) -> flag anyRevert . bytes calldata) q.ask
