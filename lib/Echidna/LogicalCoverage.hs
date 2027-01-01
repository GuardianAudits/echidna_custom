{-# OPTIONS_GHC -fspecialize-aggressively -fexpose-all-unfoldings #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}

{-# LANGUAGE GADTs #-}

module Echidna.LogicalCoverage
  ( LogicalCoverage(..)
  , CallStats(..)
  , ParamStats(..)
  , emptyLogicalCoverage
  , mergeLogicalCoverage
  , logicalCoverageToJSON
  , logicalCoverageByCore
  , updateLogicalCoverage
  , FunctionSum(..)
  , addFunctionSums
  , formatLogicalStatus
  , formatLogicalCoverageReport
  ) where

import Control.Monad (forM)
import Control.Monad.Reader (MonadReader, MonadIO)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as BS16
import Data.List (foldl', sortBy)
import Data.Map (Map)
import Data.Map.Lazy qualified as LazyMap
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Vector qualified as V
import Text.Printf (printf)

import EVM.ABI (AbiValue(..))
import EVM.Types (Addr, VM(..), VMResult(..), VMType(Concrete), EvmError(..), Expr(..))

import Echidna.ABI (calldataLengthOf, encodeSigWithName, signatureCall)
import Echidna.ContractName (contractNameForAddr)
import Echidna.Events (decodeRevertMsg)
import Echidna.LogicalCoverage.Types
  ( LogicalCoverage(..)
  , CallStats(..)
  , ParamStats(..)
  , emptyLogicalCoverage
  , emptyCallStats
  , mergeLogicalCoverage
  , mergeCallStats
  , logicalCoverageToJSON
  , trimReasons
  , forceCallStats
  , forceList
  )
import Echidna.Types.Campaign (CampaignConf(..), WorkerState(..), getNFuzzWorkers)
import Echidna.Types.Config (Env(..))
import Echidna.Types.Core (coreOf, kindsIn, nameOf)
import Echidna.Types.Signature (SolSignature)
import Echidna.Types.Tx (Tx(..), TxCall(..))

-- | For each kind of fuzz worker what its workers did together, under the name
-- that the kind has in the config.
logicalCoverageByCore :: CampaignConf -> [WorkerState] -> Map String LogicalCoverage
logicalCoverageByCore conf states = Map.fromList [ (nameOf kind, together kind) | kind <- kindsIn conf.cores ]
  where
  together kind = mergeLogicalCoverage conf.logicalCoverageMaxReasons
    [ state.logicalCoverage | state <- states, state.workerId < getNFuzzWorkers conf, coreOf conf.cores state.workerId == kind ]

-- | Count the calls of a sequence that ended in this state. Contracts and
-- revert reasons come again and again in a sequence, so their texts are made once.
updateLogicalCoverage
  :: (MonadReader Env m, MonadIO m)
  => Int
  -> VM Concrete
  -> [(Tx, VMResult Concrete)]
  -> LogicalCoverage
  -> m LogicalCoverage
updateLogicalCoverage maxReasons vm results before = do
  let called = Set.toList $ Set.fromList [ tx.dst | (tx@Tx { call = SolCall _ }, _) <- results ]
  names <- Map.fromList <$> forM called (\addr -> (addr,) <$> contractNameForAddr vm addr)
  let reasons = LazyMap.fromList [ (output, decodeRevertReason output) | (_, VMFailure (Revert (ConcreteBuf output))) <- results ]
  pure $! foldl' (countCall maxReasons names reasons) before results

countCall :: Int -> Map Addr Text -> LazyMap.Map BS.ByteString Text -> LogicalCoverage -> (Tx, VMResult Concrete) -> LogicalCoverage
countCall maxReasons names reasons (LogicalCoverage m) (tx, result) =
  case tx.call of
    SolCall solCall ->
      let contractName = names Map.! tx.dst
          sig = signatureCall solCall
          methodKey = encodeSigWithName contractName sig
          calldataLen = Just $! calldataLengthOf (snd solCall)
          success = isSuccess result
          reason = if success then Nothing else failureReason reasons result
          existing = Map.findWithDefault (emptyCallStats (length (snd solCall))) methodKey m
          !updated = applyCallUpdate maxReasons success calldataLen (snd solCall) reason existing
      -- Data.Map.Strict plus the strict update below keep each stored value
      -- fully evaluated, so it no longer retains the VM, tx, or result.
      in LogicalCoverage $! Map.insert methodKey updated m
    _ -> LogicalCoverage m

-- | Many calls of one function, counted in Rust.
data FunctionSum = FunctionSum
  { target    :: Addr
  , signature :: SolSignature
  , stats     :: CallStats        -- ^ Without the reasons
  , reverts   :: [BS.ByteString]  -- ^ What the calls reverted with, each once
  , order     :: [Int]            -- ^ For each revert, which of these it was
  }

-- | Count these calls as if they had come one by one. The order of the reverts is
-- of use when there are too many reasons, for then some are dropped on the way.
addFunctionSums :: (MonadReader Env m, MonadIO m) => Int -> VM Concrete -> [FunctionSum] -> LogicalCoverage -> m LogicalCoverage
addFunctionSums maxReasons vm sums before = do
  let called = Set.toList $ Set.fromList $ (.target) <$> sums
  names <- Map.fromList <$> forM called (\addr -> (addr,) <$> contractNameForAddr vm addr)
  let add (LogicalCoverage m) function = LogicalCoverage $! Map.insert key updated m
        where
        key = encodeSigWithName (names Map.! function.target) function.signature
        known = Map.findWithDefault (emptyCallStats $ length $ snd function.signature) key m
        texts = V.fromList $ decodeRevertReason <$> function.reverts
        reasons = foldl' (\so n -> updateReasons maxReasons so $ Just $ texts V.! n) known.revertReasons function.order
        !updated = forceCallStats (mergeCallStats known function.stats) { revertReasons = reasons }
  pure $! foldl' add before sums

formatLogicalStatus :: LogicalCoverage -> String
formatLogicalStatus (LogicalCoverage stats) =
  case selectTopMethod stats of
    Nothing -> ""
    Just (name, st) ->
      let total = st.totalCalls
          ok = st.successCalls
          pct :: Double
          pct = if total == 0 then 0 else fromIntegral ok * 100 / fromIntegral total
          arg0 = formatArg0 st
          suffix = if null arg0 then "" else ", " <> arg0
      in "logic: " <> T.unpack name <> " " <> show ok <> "/" <> show total <> " ok (" <> printf "%.1f%%" pct <> ")" <> suffix

formatLogicalCoverageReport :: Int -> LogicalCoverage -> [String]
formatLogicalCoverageReport topN (LogicalCoverage stats)
  | Map.null stats = ["Logical coverage: none"]
  | otherwise =
      "Logical coverage:" : concatMap formatEntry (take topN sorted)
  where
    sorted = sortMethods stats

formatEntry :: (Text, CallStats) -> [String]
formatEntry (name, st) =
  let total = st.totalCalls
      ok = st.successCalls
      pct :: Double
      pct = if total == 0 then 0 else fromIntegral ok * 100 / fromIntegral total
      header = "  " <> T.unpack name <> ": " <> printf "%.1f%%" pct <> " success (" <> show ok <> "/" <> show total <> ")"
      argLines = formatArgLines st
      reasonLine = formatReasonLine st.revertReasons
  in [header] <> argLines <> maybeToList reasonLine

formatArgLines :: CallStats -> [String]
formatArgLines st =
  let successLines = formatParamRanges "success" st.argStatsSuccess
      failureLines = formatParamRanges "failure" st.argStatsFailure
  in successLines <> failureLines

formatParamRanges :: String -> [ParamStats] -> [String]
formatParamRanges label =
  concatMap (\(idx, stat) -> maybeToList (formatParamRange idx label stat)) . zip [0..]

formatParamRange :: Int -> String -> ParamStats -> Maybe String
formatParamRange idx label = \case
  ParamNumeric{..} ->
    Just $ "    arg" <> show idx <> " " <> label <> " range: [" <> show minValue <> ".." <> show maxValue <> "]"
  ParamBool{..} ->
    Just $ "    arg" <> show idx <> " " <> label <> " bools: true=" <> show trueCount <> ", false=" <> show falseCount
  ParamUnsupported -> Nothing

formatReasonLine :: Map Text Int -> Maybe String
formatReasonLine reasons
  | Map.null reasons = Nothing
  | otherwise =
      let entries = sortBy compareReason (Map.toList reasons)
          formatted = T.intercalate ", " $ map (\(r, c) -> r <> " x" <> T.pack (show c)) entries
      in Just $ "    revert reasons: " <> T.unpack formatted
  where
    compareReason (k1, v1) (k2, v2) = compare v2 v1 <> compare k1 k2

selectTopMethod :: Map Text CallStats -> Maybe (Text, CallStats)
selectTopMethod stats
  | Map.null stats = Nothing
  | otherwise =
      let entries = sortMethods stats
      in case entries of
           [] -> Nothing
           (x:_) -> Just x

sortMethods :: Map Text CallStats -> [(Text, CallStats)]
sortMethods stats =
  sortBy compareMethods (Map.toList stats)
  where
    compareMethods (n1, s1) (n2, s2) =
      compare (s1.failedCalls == 0) (s2.failedCalls == 0)
        <> compare s2.failedCalls s1.failedCalls
        <> compare s2.totalCalls s1.totalCalls
        <> compare n1 n2

applyCallUpdate
  :: Int
  -> Bool
  -> Maybe Int
  -> [AbiValue]
  -> Maybe Text
  -> CallStats
  -> CallStats
applyCallUpdate maxReasons success calldataLen args reason stats =
  -- The record fields are strict, but that only reaches WHNF; force the
  -- contents of the Maybe and list fields as well.
  forceCallStats $ stats
    { totalCalls = stats.totalCalls + 1
    , successCalls = stats.successCalls + if success then 1 else 0
    , failedCalls = stats.failedCalls + if success then 0 else 1
    , calldataLenMin = updateMin stats.calldataLenMin calldataLen
    , calldataLenMax = updateMax stats.calldataLenMax calldataLen
    , revertReasons = if success then stats.revertReasons else updateReasons maxReasons stats.revertReasons reason
    , argStatsSuccess =
        if success then updateParamStatsList stats.argStatsSuccess args else stats.argStatsSuccess
    , argStatsFailure =
        if success then stats.argStatsFailure else updateParamStatsList stats.argStatsFailure args
    }

updateParamStatsList :: [ParamStats] -> [AbiValue] -> [ParamStats]
updateParamStatsList existing values =
  let targetLen = max (length existing) (length values)
      padded = existing ++ replicate (targetLen - length existing) ParamUnsupported
      updated = zipWith updateParamStats padded values
  in forceList (updated ++ drop (length updated) padded)

updateParamStats :: ParamStats -> AbiValue -> ParamStats
updateParamStats stat val =
  case classifyParam val of
    Nothing -> stat
    Just (Left num) ->
      case stat of
        ParamNumeric{..} ->
          ParamNumeric { minValue = min minValue num, maxValue = max maxValue num, count = count + 1 }
        ParamUnsupported -> ParamNumeric { minValue = num, maxValue = num, count = 1 }
        ParamBool{} -> stat
    Just (Right b) ->
      case stat of
        ParamBool{..} ->
          ParamBool { trueCount = trueCount + if b then 1 else 0
                    , falseCount = falseCount + if b then 0 else 1
                    }
        ParamUnsupported ->
          ParamBool { trueCount = if b then 1 else 0, falseCount = if b then 0 else 1 }
        ParamNumeric{} -> stat

classifyParam :: AbiValue -> Maybe (Either Integer Bool)
classifyParam = \case
  AbiUInt _ n -> Just (Left (toInteger n))
  AbiInt _ n -> Just (Left (toInteger n))
  AbiBool b -> Just (Right b)
  _ -> Nothing

updateReasons :: Int -> Map Text Int -> Maybe Text -> Map Text Int
updateReasons maxReasons reasons reason =
  case reason of
    Nothing -> reasons
    Just r ->
      let updated = Map.insertWith (+) r 1 reasons
      in trimReasons maxReasons updated

updateMin :: Ord a => Maybe a -> Maybe a -> Maybe a
updateMin existing newVal = case (existing, newVal) of
  (Nothing, x) -> x
  (x, Nothing) -> x
  (Just x, Just y) -> Just $! min x y

updateMax :: Ord a => Maybe a -> Maybe a -> Maybe a
updateMax existing newVal = case (existing, newVal) of
  (Nothing, x) -> x
  (x, Nothing) -> x
  (Just x, Just y) -> Just $! max x y

isSuccess :: VMResult Concrete -> Bool
isSuccess = \case
  VMSuccess _ -> True
  _ -> False

failureReason :: LazyMap.Map BS.ByteString Text -> VMResult Concrete -> Maybe Text
failureReason reasons = \case
  VMFailure (Revert (ConcreteBuf bs)) -> LazyMap.lookup bs reasons
  VMFailure err -> Just $ "Error(" <> T.pack (show err) <> ")"
  _ -> Nothing

decodeRevertReason :: BS.ByteString -> Text
decodeRevertReason bs =
  fromMaybe fallback (decodeRevertMsg True bs)
  where
    fallback =
      if BS.length bs >= 4
        then "CustomError(" <> selectorHex bs <> ")"
        else "UnknownRevert(" <> T.pack (show (BS.length bs)) <> ")"
    selectorHex bytes =
      let hex = decodeUtf8 (BS16.encode (BS.take 4 bytes))
      in "0x" <> hex

formatArg0 :: CallStats -> String
formatArg0 st =
  case st.argStatsSuccess of
    (ParamNumeric{..}:_) -> "arg0=[" <> show minValue <> ".." <> show maxValue <> "]"
    _ -> ""
