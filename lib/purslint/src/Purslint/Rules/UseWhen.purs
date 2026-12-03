module Purslint.Rules.UseWhen where

import Prelude

import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import Purslint.WhenUnless (applied, isPureUnit)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..))

-- | Rule: if x then y else pure unit -> when x y
useWhenRule :: Rule
useWhenRule = mkVisitorRule (RuleId "UseWhen") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    ExprIf { cond, true: trueExpr, false: falseExpr }
      | isPureUnit imports falseExpr
      , hasValue imports "when" ->
          [ LintWarning
              { ruleId: RuleId "UseWhen"
              , message: WarningMessage "if x then y else pure unit can be simplified to when x y"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: applied "when" expr cond trueExpr <#> \replacement -> Suggestion
                  { replacement: ReplacementText replacement
                  , description: SuggestionDescription "Use when instead of if/else with pure unit"
                  , requiredImports: []
                  }
              }
          ]
    _ -> []
