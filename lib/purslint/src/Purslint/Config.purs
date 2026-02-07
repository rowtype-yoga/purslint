module Purslint.Config where

import Prelude
import Data.Array (notElem)
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Foreign (Foreign)
import Purslint.Types (RuleId(..))

type Config =
  { disabledRules :: Array RuleId
  , plugins :: Array String
  , pluginOptions :: Maybe Foreign
  }

defaultConfig :: Config
defaultConfig =
  { disabledRules: []
  , plugins: []  -- No plugins enabled by default
  , pluginOptions: Nothing
  }

parseConfig :: String -> Config
parseConfig str =
  { disabledRules: rules
  , plugins: []  -- Old format, no plugins by default
  , pluginOptions: Nothing
  }
  where
  lines = str # String.split (String.Pattern "\n")
  nonEmpty = lines # Array.filter \l -> String.length l > 0 && not (isComment l)
  rules = (RuleId <<< String.trim) <$> nonEmpty

  isComment :: String -> Boolean
  isComment line = (trimmed # String.take 1) == "#"
    where
    trimmed = String.trim line

isRuleEnabled :: Config -> RuleId -> Boolean
isRuleEnabled config ruleId = notElem ruleId config.disabledRules

filterRules :: forall a. Array { ruleId :: RuleId | a } -> Config -> Array { ruleId :: RuleId | a }
filterRules rules config = rules # Array.filter \r -> r.ruleId # isRuleEnabled config
