{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RecordWildCards #-}

module Echidna.LogicalCoverage.Types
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
  , bandCount
  , bandOf
  , addToBands
  , bandsToList
  ) where

import Data.Aeson (ToJSON(..), object, (.=), encode)
import Data.Bits (countLeadingZeros, shiftR)
import Data.ByteString (ByteString)
import Data.ByteString.Lazy qualified as LBS
import Data.IntMap.Strict (IntMap)
import Data.IntMap.Strict qualified as IntMap
import Data.List (sortBy)
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Word (Word32, Word64)

import EVM.ABI (AbiType)
import EVM.Types (Addr, W256)

-- | Logical coverage of a campaign.
--
-- * 'methods': the transactions Echidna sends, keyed by the harness method.
-- * 'protocolCalls': the calls those transactions make into the code under
--   test, keyed by the called contract and method. A call counts when the
--   frames between it and the transaction are all pass-through frames: the
--   transaction's own target, or a method listed in
--   @logicalCoveragePassThrough@ (e.g. @fl.doFunctionCall@). These are the
--   values the protocol actually receives, after the harness clamped them.
data LogicalCoverage = LogicalCoverage
  { methods       :: !(Map Text CallStats)
  , protocolCalls :: !(Map Text CallStats)
  } deriving (Eq, Show)

-- | How a call into the code under test is reported, cached per worker: by
-- address, runtime codehash and selector, the report key and, when the
-- method is known, its argument types. Resolving a method scans the compiled
-- contracts, so it happens once per distinct callee.
type ProtocolCallKeys = Map (Addr, W256, Word32) (Text, Maybe [AbiType])

-- | One call into the code under test, seen while a transaction executed.
data ObservedCall = ObservedCall
  { callTarget   :: !Addr
  , callCalldata :: !ByteString
  , callSuccess  :: !Bool
  , callOutput   :: !ByteString
    -- ^ Revert data when the call failed; empty when it succeeded.
  } deriving (Eq, Show)

data CallStats = CallStats
  { totalCalls      :: !Int
  , successCalls    :: !Int
  , failedCalls     :: !Int
  , calldataLenMin  :: !(Maybe Int)
  , calldataLenMax  :: !(Maybe Int)
  , revertReasons   :: !(Map Text Int)
  , argStatsSuccess :: ![ParamStats]
  , argStatsFailure :: ![ParamStats]
  } deriving (Eq, Show)

data ParamStats
  = ParamNumeric
      { minValue :: !Integer
      , maxValue :: !Integer
      , count    :: !Int
      , bands    :: !(IntMap Int)
        -- ^ Calls per bit-length band of the absolute value: band 0 is the
        -- value 0, band @b@ (1..32) holds values of @8b-7@ to @8b@ bits.
      , negative :: !Int
        -- ^ Calls with a negative value (signed integers only).
      }
  | ParamBool
      { trueCount  :: !Int
      , falseCount :: !Int
      }
  | ParamUnsupported
  deriving (Eq, Show)

instance ToJSON ParamStats where
  toJSON = \case
    ParamNumeric{..} ->
      object
        [ "kind" .= ("numeric" :: Text)
        , "min" .= minValue
        , "max" .= maxValue
        , "count" .= count
        , "bands" .= bandsToList bands
        , "negative" .= negative
        ]
    ParamBool{..} ->
      object
        [ "kind" .= ("bool" :: Text)
        , "true" .= trueCount
        , "false" .= falseCount
        ]
    ParamUnsupported ->
      object [ "kind" .= ("unsupported" :: Text) ]

instance ToJSON CallStats where
  toJSON CallStats{..} =
    object
      [ "totalCalls" .= totalCalls
      , "successCalls" .= successCalls
      , "failedCalls" .= failedCalls
      , "calldataLenMin" .= calldataLenMin
      , "calldataLenMax" .= calldataLenMax
      , "revertReasons" .= revertReasons
      , "argStatsSuccess" .= argStatsSuccess
      , "argStatsFailure" .= argStatsFailure
      ]

instance ToJSON LogicalCoverage where
  toJSON lc =
    object
      [ "schemaVersion" .= (2 :: Int)
      , "bandBits" .= (8 :: Int)
      , "methods" .= lc.methods
      , "protocolCalls" .= lc.protocolCalls
      ]

logicalCoverageToJSON :: LogicalCoverage -> LBS.ByteString
logicalCoverageToJSON = encode

emptyLogicalCoverage :: LogicalCoverage
emptyLogicalCoverage = LogicalCoverage mempty mempty

-- | Number of bit-length bands: the value 0, then 32 bands of 8 bits.
bandCount :: Int
bandCount = 33

-- | The band of an integer's absolute value.
bandOf :: Integer -> Int
bandOf n
  | n == 0 = 0
  | otherwise = (bitLength (abs n) - 1) `div` 8 + 1
  where
    -- At most four steps for a 256-bit value.
    bitLength :: Integer -> Int
    bitLength = go 0
      where
        go !acc x
          | x >= word64Limit = go (acc + 64) (x `shiftR` 64)
          | otherwise = acc + (64 - countLeadingZeros (fromInteger x :: Word64))
        word64Limit = 2 ^ (64 :: Int) :: Integer

addToBands :: Integer -> IntMap Int -> IntMap Int
addToBands n = IntMap.insertWith (+) (min (bandCount - 1) (bandOf n)) 1

-- | All bands in order, zeros included, so every report has the same columns.
bandsToList :: IntMap Int -> [Int]
bandsToList m = [IntMap.findWithDefault 0 b m | b <- [0 .. bandCount - 1]]

emptyCallStats :: Int -> CallStats
emptyCallStats argCount =
  CallStats
    { totalCalls = 0
    , successCalls = 0
    , failedCalls = 0
    , calldataLenMin = Nothing
    , calldataLenMax = Nothing
    , revertReasons = mempty
    , argStatsSuccess = replicate argCount ParamUnsupported
    , argStatsFailure = replicate argCount ParamUnsupported
    }

mergeLogicalCoverage :: Int -> [LogicalCoverage] -> LogicalCoverage
mergeLogicalCoverage maxReasons coverages =
  LogicalCoverage
    { methods = mergeMaps (.methods)
    , protocolCalls = mergeMaps (.protocolCalls)
    }
  where
    mergeMaps field = Map.map trimStats $ Map.unionsWith mergeCallStats (map field coverages)
    trimStats cs = cs { revertReasons = trimReasons maxReasons cs.revertReasons }

mergeCallStats :: CallStats -> CallStats -> CallStats
mergeCallStats a b =
  forceCallStats $ CallStats
    { totalCalls = a.totalCalls + b.totalCalls
    , successCalls = a.successCalls + b.successCalls
    , failedCalls = a.failedCalls + b.failedCalls
    , calldataLenMin = minMaybe a.calldataLenMin b.calldataLenMin
    , calldataLenMax = maxMaybe a.calldataLenMax b.calldataLenMax
    , revertReasons = Map.unionWith (+) a.revertReasons b.revertReasons
    , argStatsSuccess = mergeParamStatsList a.argStatsSuccess b.argStatsSuccess
    , argStatsFailure = mergeParamStatsList a.argStatsFailure b.argStatsFailure
    }

mergeParamStatsList :: [ParamStats] -> [ParamStats] -> [ParamStats]
mergeParamStatsList a b =
  let targetLen = max (length a) (length b)
      pad xs = xs ++ replicate (targetLen - length xs) ParamUnsupported
      zipped = zipWith mergeParamStats (pad a) (pad b)
  in forceList zipped

mergeParamStats :: ParamStats -> ParamStats -> ParamStats
mergeParamStats x y = case (x, y) of
  (ParamNumeric minA maxA countA bandsA negA, ParamNumeric minB maxB countB bandsB negB) ->
    ParamNumeric
      { minValue = min minA minB
      , maxValue = max maxA maxB
      , count = countA + countB
      , bands = IntMap.unionWith (+) bandsA bandsB
      , negative = negA + negB
      }
  (ParamBool tA fA, ParamBool tB fB) ->
    ParamBool { trueCount = tA + tB, falseCount = fA + fB }
  (ParamUnsupported, other) -> other
  (other, ParamUnsupported) -> other
  _ -> x

trimReasons :: Int -> Map Text Int -> Map Text Int
trimReasons maxReasons reasons
  | maxReasons <= 0 = mempty
  | Map.size reasons <= maxReasons = reasons
  | otherwise = Map.fromList $ take maxReasons $ sortBy compareReason (Map.toList reasons)
  where
    compareReason (k1, v1) (k2, v2) = compare v2 v1 <> compare k1 k2

-- | Evaluate the parts of a 'CallStats' that its strict fields leave at WHNF:
-- the values inside the 'Maybe' fields and every list element. 'ParamStats'
-- fields are strict, so WHNF of each element is enough. Without this, each
-- per-call update leaves a thunk that keeps the previous stats alive.
forceCallStats :: CallStats -> CallStats
forceCallStats cs =
  forceMaybe cs.calldataLenMin
    `seq` forceMaybe cs.calldataLenMax
    `seq` forceList cs.argStatsSuccess
    `seq` forceList cs.argStatsFailure
    `seq` cs
  where
    forceMaybe = maybe () (`seq` ())

-- | Evaluate the spine and every element of a list to WHNF.
forceList :: [a] -> [a]
forceList xs = foldr seq () xs `seq` xs

minMaybe :: Ord a => Maybe a -> Maybe a -> Maybe a
minMaybe a b = case (a, b) of
  (Nothing, x) -> x
  (x, Nothing) -> x
  (Just x, Just y) -> Just $! min x y

maxMaybe :: Ord a => Maybe a -> Maybe a -> Maybe a
maxMaybe a b = case (a, b) of
  (Nothing, x) -> x
  (x, Nothing) -> x
  (Just x, Just y) -> Just $! max x y
