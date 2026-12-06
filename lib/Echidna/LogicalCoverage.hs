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
  , updateLogicalCoverage
  , recordProtocolCalls
  , ObservedCall(..)
  , ProtocolCallKeys
  , formatLogicalStatus
  , formatLogicalCoverageReport
  ) where

import Control.Monad (foldM)
import Control.Monad.Reader (MonadReader, MonadIO, asks)
import Data.Binary.Get (runGetOrFail)
import Data.Bits (shiftL, (.|.))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as BS16
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortBy)
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8)
import Data.Vector qualified as V
import Data.Word (Word32)
import Text.Printf (printf)

import EVM.ABI (AbiType, AbiValue(..), abiValueType, getAbiSeq)
import EVM.Dapp (DappInfo(..))
import EVM.Solidity (Method(..), SolcContract(..))
import EVM.Types (VM(..), VMResult(..), VMType(Concrete), EvmError(..), Expr(..), Contract(..), FunctionSelector(..))
-- The fields of hevm's Env (vm.env.contracts); its name clashes with Echidna's Env.
import EVM.Types qualified as EVM (Env(..))

import Echidna.ABI (signatureCall, encodeSig, encodeSigWithName, abiCalldata)
import Echidna.ContractName (contractNameForAddr)
import Echidna.Events (decodeRevertMsg)
import Echidna.SourceMapping (findSrcByMetadata)
import Echidna.SymExec.Symbolic (forceWord)
import Echidna.LogicalCoverage.Types
  ( LogicalCoverage(..)
  , CallStats(..)
  , ParamStats(..)
  , emptyLogicalCoverage
  , emptyCallStats
  , mergeLogicalCoverage
  , logicalCoverageToJSON
  , trimReasons
  , forceCallStats
  , forceList
  , ObservedCall(..)
  , ProtocolCallKeys
  , addToBands
  )
import Echidna.Types.Config (Env(..))
import Echidna.Types.Signature (SolCall)
import Echidna.Types.Tx (Tx(..), TxCall(..))

updateLogicalCoverage
  :: (MonadReader Env m, MonadIO m)
  => Int
  -> VM Concrete
  -> Tx
  -> VMResult Concrete
  -> LogicalCoverage
  -> m LogicalCoverage
updateLogicalCoverage maxReasons vm tx result lc =
  let m = lc.methods in
  case tx.call of
    SolCall solCall -> do
      contractName <- contractNameForAddr vm tx.dst
      let sig = signatureCall solCall
      let methodKey = encodeSigWithName contractName sig
      let calldataLen = calldataLength solCall
      let success = isSuccess result
      let reason = if success then Nothing else failureReason result
      let existing = Map.findWithDefault (emptyCallStats (length (snd solCall))) methodKey m
      let !updated = applyCallUpdate maxReasons success calldataLen (snd solCall) reason existing
      -- Data.Map.Strict plus the strict update below keep each stored value
      -- fully evaluated, so it no longer retains the VM, tx, or result.
      pure $! lc { methods = Map.insert methodKey updated m }
    _ -> pure lc

-- | Fold the calls a transaction made into the code under test into
-- 'protocolCalls'. Each call is keyed by the called contract and method; its
-- arguments are decoded with that method's ABI, so the argument stats are
-- the values the protocol received.
recordProtocolCalls
  :: (MonadReader Env m, MonadIO m)
  => Int
  -> VM Concrete
  -> ProtocolCallKeys
  -> [ObservedCall]
  -> LogicalCoverage
  -> m (ProtocolCallKeys, LogicalCoverage)
recordProtocolCalls maxReasons vm keys0 calls lc0 =
  foldM step (keys0, lc0) calls
  where
    step (keys, lc) call = do
      (keys', (key, argTypes)) <- resolveProtocolCall vm keys call
      let args = maybe [] (decodeArgs call.callCalldata) argTypes
          reason = if call.callSuccess then Nothing else Just (decodeRevertReason call.callOutput)
          argCount = maybe 0 length argTypes
          existing = Map.findWithDefault (emptyCallStats argCount) key lc.protocolCalls
          !updated = applyCallUpdate maxReasons call.callSuccess (Just (BS.length call.callCalldata)) args reason existing
      pure (keys', lc { protocolCalls = Map.insert key updated lc.protocolCalls })

-- | The report key and argument types of a call, from the cache when seen
-- before. The method comes from the callee's own ABI; a proxy's ABI lacks
-- the implementation's methods, so those come from all compiled ABIs and
-- the key names the proxy by its label, or by name and address.
resolveProtocolCall
  :: (MonadReader Env m, MonadIO m)
  => VM Concrete
  -> ProtocolCallKeys
  -> ObservedCall
  -> m (ProtocolCallKeys, (Text, Maybe [AbiType]))
resolveProtocolCall vm keys call = do
  let contract = Map.lookup (LitAddr call.callTarget) vm.env.contracts
      codehash = maybe 0 (\c -> forceWord c.codehash) contract
      selector = selectorOf call.callCalldata
      cacheKey = (call.callTarget, codehash, fromMaybe 0 selector)
  case Map.lookup cacheKey keys of
    Just resolved -> pure (keys, resolved)
    Nothing -> do
      dapp <- asks (.dapp)
      name <- contractNameForAddr vm call.callTarget
      let own = contract >>= \c -> findSrcByMetadata c dapp
          ownMethod = do
            solc <- own
            sel <- selector
            Map.lookup (FunctionSelector sel) solc.abiMap
          anyMethod = selector >>= \sel -> Map.lookup (FunctionSelector sel) dapp.abiMap
          instanceName = fromMaybe (name <> "@" <> T.pack (show call.callTarget)) (Map.lookup call.callTarget vm.labels)
          resolved = case (ownMethod, anyMethod, selector) of
            (Just method, _, _) -> (name <> "." <> method.methodSignature, Just (map snd method.inputs))
            (Nothing, Just method, _) -> (instanceName <> "." <> method.methodSignature, Just (map snd method.inputs))
            (Nothing, Nothing, Just sel) -> (instanceName <> "." <> selectorText sel, Nothing)
            (Nothing, Nothing, Nothing) -> (instanceName <> ".fallback()", Nothing)
      pure (Map.insert cacheKey resolved keys, resolved)

selectorOf :: ByteString -> Maybe Word32
selectorOf cd
  | BS.length cd < 4 = Nothing
  | otherwise = Just $ BS.foldl' (\acc b -> (acc `shiftL` 8) .|. fromIntegral b) 0 (BS.take 4 cd)

selectorText :: Word32 -> Text
selectorText sel = T.pack (printf "0x%08x" sel)

-- | Arguments decoded with the method's types; none when the calldata does
-- not decode (a call made with hand-built calldata may not).
decodeArgs :: ByteString -> [AbiType] -> [AbiValue]
decodeArgs cd types =
  case runGetOrFail (getAbiSeq (length types) types) (LBS.fromStrict (BS.drop 4 cd)) of
    Right (_, _, values) -> V.toList values
    Left _ -> []

formatLogicalStatus :: LogicalCoverage -> String
formatLogicalStatus lc =
  case selectTopMethod lc.methods of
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
formatLogicalCoverageReport topN lc
  | Map.null lc.methods && Map.null lc.protocolCalls = ["Logical coverage: none"]
  | otherwise =
      section "Logical coverage:" lc.methods
        <> section "Protocol calls:" lc.protocolCalls
  where
    section title stats
      | Map.null stats = []
      | otherwise = title : concatMap formatEntry (take topN (sortMethods stats))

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
          ParamNumeric
            { minValue = min minValue num
            , maxValue = max maxValue num
            , count = count + 1
            , bands = addToBands num bands
            , negative = negative + if num < 0 then 1 else 0
            }
        ParamUnsupported ->
          ParamNumeric
            { minValue = num
            , maxValue = num
            , count = 1
            , bands = addToBands num mempty
            , negative = if num < 0 then 1 else 0
            }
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

calldataLength :: SolCall -> Maybe Int
calldataLength (fname, args) =
  let sig = encodeSig (fname, abiValueType <$> args)
      calldata = abiCalldata sig (V.fromList args)
  in Just $! BS.length calldata

isSuccess :: VMResult Concrete -> Bool
isSuccess = \case
  VMSuccess _ -> True
  _ -> False

failureReason :: VMResult Concrete -> Maybe Text
failureReason = \case
  VMFailure (Revert (ConcreteBuf bs)) -> Just $ decodeRevertReason bs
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
