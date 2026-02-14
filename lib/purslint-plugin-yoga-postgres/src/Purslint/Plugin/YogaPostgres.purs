module Purslint.Plugin.YogaPostgres (plugin) where

import Purslint.Plugin (Plugin)
import Purslint.Plugin.YogaPostgres.Rules.InvalidOperator (invalidOperatorRule)
import Purslint.Plugin.YogaPostgres.Rules.UnknownFunction (unknownFunctionRule)
import Purslint.Plugin.YogaPostgres.Rules.UnbalancedParens (unbalancedParensRule)
import Purslint.Plugin.YogaPostgres.Rules.InvalidLimitOffset (invalidLimitOffsetRule)

plugin :: Plugin
plugin =
  { metadata:
      { name: "yoga-postgres"
      , version: "1.0.0"
      , description: "SQL fragment validation for Yoga.Postgres type-level DSL"
      }
  , capabilities:
      { rules:
          [ invalidOperatorRule
          , unknownFunctionRule
          , unbalancedParensRule
          , invalidLimitOffsetRule
          ]
      , completionProviders: []
      , hoverProviders: []
      , codeActionProviders: []
      , signatureHelpProviders: []
      }
  }
