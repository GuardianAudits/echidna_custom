module Echidna.Types.Engine where

import Data.Text (Text)

-- | Which EVM runs the calls of a campaign
data Engine
  = Hevm
  | FastEvm -- ^ evm2, and hevm for what evm2 refuses
  | CompareEngines -- ^ both for every call; reports each difference and goes on with hevm's result
  deriving (Eq, Show)

-- | As in the config file
engineName :: Engine -> Text
engineName = \case
  Hevm -> "hevm"
  FastEvm -> "evm2"
  CompareEngines -> "compare"
