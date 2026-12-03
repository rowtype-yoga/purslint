module Purslint.Rules.BooleanComparison where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument, printOperand)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Operator(..), QualifiedName(..))

-- | HLint: comparing with a Boolean literal says the value twice. `x == true` is `x`,
-- | `x == false` is `not x`, and `/=` the other way round.
booleanComparisonRule :: Rule
booleanComparisonRule = mkVisitorRule (RuleId "BooleanComparison") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprOp left operations
      | [ Tuple (QualifiedName { module: Nothing, name: Operator operator }) right ] <- NEA.toArray operations
      , operator == "==" || operator == "/="
      , Just { value, literal } <- comparison left right ->
          if literal == (operator == "==") then
            [ fixable "BooleanComparison" Hint "Comparing with true is the value itself" (rangeOf expr) (printOperand value) [] ]
          else if hasValue ctx.imports "not" then
            [ fixable "BooleanComparison" Hint "Comparing with false is not" (rangeOf expr) ("not " <> printArgument value) [] ]
          else []
    _ -> []

  comparison left right = case left, right of
    _, ExprBoolean _ literal -> Just { value: left, literal }
    ExprBoolean _ literal, _ -> Just { value: right, literal }
    _, _ -> Nothing
