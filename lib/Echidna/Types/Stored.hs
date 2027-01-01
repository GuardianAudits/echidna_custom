-- | What workers of deep kinds do with the numbers that calls wrote to the storage.
module Echidna.Types.Stored where

import Data.Aeson (FromJSON(..), withObject, (.:?), (.!=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import GHC.Generics (Generic)

-- | Rules that are off until an A/B run has measured them. The key @stored@ of the config,
-- see 'Echidna.Types.Campaign.rulesFor' for who goes by them.
data StoredConf = StoredConf
  { inStructs   :: !Bool
    -- ^ Whether a remembered number also goes into fields of structs and into dynamic arrays
  , byWriteKind :: !Bool
    -- ^ Whether a number that was overwritten in place counts for more than a new entry
  } deriving (Eq, Show, Generic)

defaultStoredConf :: StoredConf
defaultStoredConf = StoredConf { inStructs = False, byWriteKind = False }

instance FromJSON StoredConf where
  parseJSON = withObject "stored" $ \o ->
    -- a name with a mistake in it would else be a run without the rule
    case filter (`notElem` ["inStructs", "byWriteKind"]) (KeyMap.keys o) of
      unknown : _ -> fail $ "stored: unknown key " <> Key.toString unknown <> ", known are inStructs, byWriteKind"
      [] -> StoredConf
        <$> o .:? "inStructs" .!= defaultStoredConf.inStructs
        <*> o .:? "byWriteKind" .!= defaultStoredConf.byWriteKind
