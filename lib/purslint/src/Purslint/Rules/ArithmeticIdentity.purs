module Purslint.Rules.ArithmeticIdentity where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Layout (printOperand)
import Purslint.Match (isIntLiteral, notParenthesised, operation)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr)

-- | HLint: adding 0 or multiplying by 1 changes nothing: `x + 0`, `0 + x`, `x - 0`,
-- | `x * 1` and `1 * x` are `x`. The literals make these Ints, where it always holds.
arithmeticIdentityRule :: Rule
arithmeticIdentityRule = mkVisitorRule (RuleId "ArithmeticIdentity") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case operation expr of
    Just { left, operator, right }
      | (operator == "+" || operator == "-") && isIntLiteral 0 right -> fix left
      | operator == "+" && isIntLiteral 0 left -> fix right
      | operator == "*" && isIntLiteral 1 right -> fix left
      | operator == "*" && isIntLiteral 1 left -> fix right
    _ -> []
    where
    fix kept = [ fixable "ArithmeticIdentity" Hint "Adding 0 or multiplying by 1 changes nothing" (rangeOf expr) (printOperand kept) [] ]
