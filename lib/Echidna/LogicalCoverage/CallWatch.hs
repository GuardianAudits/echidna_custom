{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}

-- | Finds, while a transaction executes, the calls it makes into the code
-- under test, so logical coverage can report the values the protocol
-- receives rather than the values Echidna generated for the harness.
--
-- The watch follows hevm's frame stack one instruction at a time. A frame is
-- /pass-through/ when it is the transaction itself, a call back into the
-- transaction's target, or a call to a method listed in
-- @logicalCoveragePassThrough@ (the harness helpers that forward a call, such
-- as @fl.doFunctionCall@). The first plain @CALL@ whose enclosing frames are
-- all pass-through is a protocol call. Calls the protocol makes in turn,
-- cheatcode calls, @STATICCALL@s (views) and @DELEGATECALL@s are not
-- recorded.
--
-- hevm records traces only with @allEvents@, so the fuzzing loop cannot read
-- them; watching the frame stack costs one list length per instruction.
module Echidna.LogicalCoverage.CallWatch
  ( CallWatch
  , WatchConf(..)
  , newCallWatch
  , watchStep
  , watchedCalls
  , passThroughSelectors
  ) where

import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import Data.Word (Word32)

import EVM (cheatCode)
import EVM.Types
  ( VM(..), VMType(Concrete), Frame(..), FrameContext(..), FrameState(..), Expr(..)
  , Addr, abiKeccak, FunctionSelector(..)
  )

import Echidna.LogicalCoverage.Types (ObservedCall(..))

data WatchConf = WatchConf
  { txTarget    :: !Addr
  , passThrough :: !(Set Word32)
  }

-- | What one frame on hevm's stack is to the watch.
data FrameKind
  = PassThrough
  | Recorded !Addr !ByteString
    -- ^ A protocol call: its target and calldata, until it returns.
  | Inner
    -- ^ Anything else, and everything below it.

data CallWatch = CallWatch
  { depth :: !Int
    -- ^ Length of hevm's frame stack when last seen.
  , kinds :: ![FrameKind]
    -- ^ One per frame, innermost first.
  , calls :: ![ObservedCall]
    -- ^ Finished protocol calls, latest first.
  }

newCallWatch :: CallWatch
newCallWatch = CallWatch 0 [] []

-- | The finished protocol calls, in the order they were made.
watchedCalls :: CallWatch -> [ObservedCall]
watchedCalls = reverse . (.calls)

-- | Selectors of the configured pass-through methods, e.g.
-- @doFunctionCall(address,bytes)@.
passThroughSelectors :: [Text] -> Set Word32
passThroughSelectors = Set.fromList . map (\s -> (abiKeccak (encodeUtf8 s)).unFunctionSelector)

-- | Look at the VM before the next instruction runs. Frames enter and leave
-- one at a time, so comparing the stack's length with the last one seen
-- finds every call and every return.
watchStep :: WatchConf -> CallWatch -> VM Concrete -> CallWatch
watchStep conf !watch vm
  | d == watch.depth = watch
  | d > watch.depth =
      let entered = classify conf (all isPass watch.kinds) vm
          extra = replicate (d - watch.depth - 1) Inner
      in watch { depth = d, kinds = entered : extra ++ watch.kinds }
  | otherwise =
      let (popped, rest) = splitAt (watch.depth - d) watch.kinds
          finished = case popped of
            -- The frame that returned to the frame now running: hevm has
            -- pushed its success flag and set the return data.
            [Recorded addr cd] -> [returned addr cd]
            _ -> [ObservedCall addr cd False BS.empty | Recorded addr cd <- popped]
      in watch { depth = d, kinds = rest, calls = finished ++ watch.calls }
  where
    d = length vm.frames
    returned addr cd =
      let ok = case vm.state.stack of
            Lit 1 : _ -> True
            _ -> False
          out = case vm.state.returndata of
            ConcreteBuf bs | not ok -> bs
            _ -> BS.empty
      in ObservedCall addr cd ok out

isPass :: FrameKind -> Bool
isPass = \case
  PassThrough -> True
  _ -> False

-- | The frame just entered, at the head of hevm's stack.
classify :: WatchConf -> Bool -> VM Concrete -> FrameKind
classify conf enclosingPass vm =
  case vm.frames of
    Frame { context = CallContext { target, context, calldata } } : _
      | not enclosingPass -> Inner
      | target == cheatCode -> Inner
      | target /= context -> Inner
      | vm.state.static -> Inner
      | LitAddr addr <- target, ConcreteBuf cd <- calldata ->
          if addr == conf.txTarget || isPassThrough cd
            then PassThrough
            else Recorded addr cd
    _ -> Inner
  where
    isPassThrough cd = case selectorOf cd of
      Just sel -> sel `Set.member` conf.passThrough
      Nothing -> False

selectorOf :: ByteString -> Maybe Word32
selectorOf cd
  | BS.length cd < 4 = Nothing
  | otherwise = Just $ BS.foldl' (\acc b -> acc * 256 + fromIntegral b) 0 (BS.take 4 cd)
