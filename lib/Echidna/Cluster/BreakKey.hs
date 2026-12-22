-- | Which breaks count as the same. Shards, the hub and the launcher all use
-- this, so that a number of breaks means the same thing everywhere.
module Echidna.Cluster.BreakKey
  ( BreakKey(..)
  , BreakCause(..)
  , breakKey
  , groupId
  , knownReason
  , withoutNumbers
  ) where

import Data.Char (isAlphaNum, isDigit, isHexDigit)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (encodeUtf8)

import EVM.Types (keccak')

-- | Equal handler and equal reason, apart from the numbers in it. Without a
-- reason nothing says that two breaks are the same, so each one gets a group
-- of its own.
data BreakKey = BreakKey
  { handler :: !Text
  , sameAs :: !BreakCause
  } deriving (Eq, Ord, Show)

data BreakCause
  = KnownReason !Text
  | UnknownReason !Text
    -- ^ Holds what sets it apart: the id of the break
  deriving (Eq, Ord, Show)

-- | From handler, reason, and what to go by when there is no reason.
breakKey :: Text -> Maybe Text -> Text -> BreakKey
breakKey handler reason other = BreakKey
  { handler
  , sameAs = case reason of
      Just r | not (T.null (T.strip r)) -> KnownReason (withoutNumbers r)
      _ -> UnknownReason other
  }

knownReason :: BreakKey -> Bool
knownReason key = case key.sameAs of
  KnownReason _ -> True
  UnknownReason _ -> False

-- | A short name of the group, equal on all hosts.
groupId :: BreakKey -> Text
groupId = T.take 16 . T.drop 2 . T.pack . show . keccak' . encodeUtf8 . T.pack . show

-- | Replace every number, decimal or hexadecimal, by @#@: assertion texts
-- contain the compared values. A minus sign goes too. Digits that belong to a
-- name stay, as in @token0@ and in the property id @LIQ-01@: two properties
-- must not become one.
withoutNumbers :: Text -> Text
withoutNumbers = T.concat . go False
  where
    go inName t = case T.uncons t of
      Nothing -> []
      Just (c, rest)
        | c == '-', Just (d, _) <- T.uncons rest, isDigit d, not inName -> go False rest
        | isDigit c && not inName -> "#" : go False (T.drop (numberLength t) t)
        | otherwise -> T.singleton c : go (isAlphaNum c || c == '_' || (c == '-' && inName)) rest
    numberLength t = case T.takeWhile isHexDigit <$> T.stripPrefix "0x" t of
      Just digits | not (T.null digits) -> 2 + T.length digits
      _ -> T.length (T.takeWhile isDigit t)
