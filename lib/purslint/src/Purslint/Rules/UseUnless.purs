module Purslint.Rules.UseUnless where

import Prelude

import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import Purslint.WhenUnless (applied, isPureUnit)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..))

-- | Rule: if x then pure unit else y -> unless x y
useUnlessRule :: Rule
useUnlessRule = mkVisitorRule (RuleId "UseUnless") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    ExprIf { cond, true: trueExpr, false: falseExpr }
      | isPureUnit imports trueExpr
      , hasValue imports "unless" ->
          [ LintWarning
              { ruleId: RuleId "UseUnless"
              , message: WarningMessage "if x then pure unit else y can be simplified to unless x y"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: applied "unless" expr cond falseExpr <#> \replacement -> Suggestion
                  { replacement: ReplacementText replacement
                  , description: SuggestionDescription "Use unless instead of if/else with pure unit"
                  , requiredImports: []
                  }
              }
          ]
    _ -> []
