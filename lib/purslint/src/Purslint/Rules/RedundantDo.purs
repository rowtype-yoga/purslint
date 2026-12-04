module Purslint.Rules.RedundantDo where

import Prelude

import Data.Array.NonEmpty as NEA
import Purslint.Layout (printNodeAt)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (DoStatement(..), Expr(..))

-- | HLint: a `do` block with a single expression is that expression.
redundantDoRule :: Rule
redundantDoRule = mkVisitorRule (RuleId "RedundantDo") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    ExprDo { statements }
      | [ DoDiscard only ] <- NEA.toArray statements ->
          [ fixable "RedundantDo" Hint "A do block with a single expression is that expression" (rangeOf expr) (printNodeAt (rangeOf expr).start.column only) [] ]
    _ -> []
