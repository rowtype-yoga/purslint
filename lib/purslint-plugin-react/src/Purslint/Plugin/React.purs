module Purslint.Plugin.React (plugin) where

import Prelude
import Purslint.Plugin (Plugin)
import Purslint.Plugin.React.Rules.TopLevelComponentOnly as TopLevel
import Purslint.Plugin.React.Completion as Completion

plugin :: Plugin
plugin =
  { metadata:
      { name: "yoga-react"
      , version: "1.0.0"
      , description: "React-specific linting rules and IDE features for Yoga.React"
      }
  , capabilities:
      { rules: [ TopLevel.topLevelComponentOnlyRule ]
      , completionProviders: [ Completion.propsCompletionProvider ]
      , hoverProviders: []
      , codeActionProviders: []
      }
  }
