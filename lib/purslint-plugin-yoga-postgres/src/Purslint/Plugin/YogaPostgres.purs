module Purslint.Plugin.YogaPostgres (plugin) where

import Purslint.Plugin (Plugin)
import Purslint.Plugin.YogaPostgres.Rules.InvalidOperator (invalidOperatorRule)
import Purslint.Plugin.YogaPostgres.Rules.UnknownFunction (unknownFunctionRule)
import Purslint.Plugin.YogaPostgres.Rules.UnbalancedParens (unbalancedParensRule)
import Purslint.Plugin.YogaPostgres.Rules.InvalidLimitOffset (invalidLimitOffsetRule)
import Purslint.Plugin.YogaPostgres.Rules.InvalidPredicateStructure (invalidPredicateStructureRule)
import Purslint.Plugin.YogaPostgres.Rules.InvalidOrderByStructure (invalidOrderByStructureRule)
import Purslint.Plugin.YogaPostgres.Completion (sqlCompletionProvider)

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
          , invalidPredicateStructureRule
          , invalidOrderByStructureRule
          ]
      , completionProviders: [ sqlCompletionProvider ]
      , hoverProviders: []
      , codeActionProviders: []
      , signatureHelpProviders: []
      }
  }
