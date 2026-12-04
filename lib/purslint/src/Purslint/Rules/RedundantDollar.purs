module Purslint.Rules.RedundantDollar where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Layout (printArgument)
import Purslint.Match (notParenthesised, operation, singleLine, unparen)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..))

-- | HLint: `f $ x` with an atomic `x` is just `f x`.
redundantDollarRule :: Rule
redundantDollarRule = mkVisitorRule (RuleId "RedundantDollar") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case operation expr of
    Just { left, operator: "$", right }
      | atomic right
      , applicable left
      , singleLine expr ->
          [ fixable "RedundantDollar" Hint "$ before an atomic argument is redundant" (rangeOf expr) (printExpr left <> " " <> printArgument right) [] ]
    _ -> []

  applicable = case _ of
    ExprIdent _ -> true
    ExprApp _ _ -> true
    ExprParens _ -> true
    _ -> false

  atomic expr = case unparen expr of
    ExprIdent _ -> true
    ExprConstructor _ -> true
    ExprInt _ _ -> true
    ExprNumber _ _ -> true
    ExprString _ _ -> true
    ExprChar _ _ -> true
    ExprBoolean _ _ -> true
    ExprArray _ -> true
    ExprRecord _ -> true
    ExprRecordAccessor _ -> true
    _ -> false
