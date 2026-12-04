module Purslint.Rules.CompareWithEmpty where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Match (applied, isIntLiteral, notParenthesised, operation, unparen)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Wrapped(..))

-- | HLint: emptiness is `null`. `xs == []` is `null xs`, and `xs /= []`, `length xs > 0`
-- | and `length xs /= 0` are `not (null xs)`.
compareWithEmptyRule :: Rule
compareWithEmptyRule = mkVisitorRule (RuleId "CompareWithEmpty") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = notParenthesised (checkExpr ctx) }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case operation expr of
    Just { left, operator, right } | hasValue ctx.imports "not" || operator == "==" -> case operator of
      "==" | isEmptyArray right -> fix ("null " <> printArgument left)
           | isEmptyArray left -> fix ("null " <> printArgument right)
      "/=" | isEmptyArray right -> fix ("not (null " <> printArgument left <> ")")
           | isEmptyArray left -> fix ("not (null " <> printArgument right <> ")")
           | Just [ structure ] <- applied "length" left, isIntLiteral 0 right -> fix ("not (null " <> printArgument structure <> ")")
      ">" | Just [ structure ] <- applied "length" left, isIntLiteral 0 right -> fix ("not (null " <> printArgument structure <> ")")
      "<" | Just [ structure ] <- applied "length" right, isIntLiteral 0 left -> fix ("not (null " <> printArgument structure <> ")")
      _ -> []
    _ -> []
    where
    fix replacement = [ fixable "CompareWithEmpty" Hint "Check emptiness with null" (rangeOf expr) replacement [ importing "Data.Foldable" "null" ] ]

  isEmptyArray expr = case unparen expr of
    ExprArray (Wrapped { value: Nothing }) -> true
    _ -> false
