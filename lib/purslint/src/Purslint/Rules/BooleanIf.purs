module Purslint.Rules.BooleanIf where

import Prelude

import Purslint.Layout (printOperand)
import Purslint.Match (isBooleanLiteral, notParenthesised, singleLine)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..))

-- | HLint: `if a then b else false` is `a && b`, `if a then true else b` is `a || b`.
-- | Both evaluate `b` only when the `if` would.
booleanIfRule :: Rule
booleanIfRule = mkVisitorRule (RuleId "BooleanIf") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    ExprIf { cond, true: whenTrue, false: whenFalse }
      | singleLine expr, isBooleanLiteral false whenFalse, not (isBooleanLiteral true whenTrue) ->
          fix (printOperand cond <> " && " <> printOperand whenTrue)
      | singleLine expr, isBooleanLiteral true whenTrue, not (isBooleanLiteral false whenFalse) ->
          fix (printOperand cond <> " || " <> printOperand whenFalse)
    _ -> []
    where
    fix replacement = [ fixable "BooleanIf" Hint "An if with a Boolean literal branch is && or ||" (rangeOf expr) replacement [] ]
