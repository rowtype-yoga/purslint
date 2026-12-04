module Purslint.Rules.UseElem where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Purslint.Layout (printArgument)
import Purslint.Match (applied, isName, lambdaOf, notParenthesised, operation, unparen)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import Purslint.Variables (variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..))

-- | HLint: `any (_ == a)` is `elem a`, `all (_ /= a)` is `notElem a`, and `any identity`
-- | and `all identity` are `or` and `and`.
useElemRule :: Rule
useElemRule = mkVisitorRule (RuleId "UseElem") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case quantifier expr of
    Just { name, predicate, rest }
      | isName "identity" predicate ->
          fix (if name == "any" then "or" else "and") "" rest
      | Just element <- comparedWith (if name == "any" then "==" else "/=") predicate ->
          fix (if name == "any" then "elem" else "notElem") (" " <> printArgument element) rest
    _ -> []
    where
    fix function argument rest =
      [ fixable "UseElem" Hint ("Use " <> function) (rangeOf expr) (function <> argument <> rest) [ importing "Data.Foldable" function ] ]

  quantifier expr = Array.findMap (\name -> applied name expr <#> \args -> { name, args }) [ "any", "all" ] >>= \{ name, args } ->
    case args of
      [ predicate ] -> Just { name, predicate, rest: "" }
      [ predicate, structure ] -> Just { name, predicate, rest: " " <> printArgument structure }
      _ -> Nothing

  -- The `a` of `(_ == a)`, `(a == _)` or `\x -> x == a`, when `a` doesn't mention `x`.
  comparedWith operator predicate = case operation predicate, lambdaOf predicate of
    Just { left, operator: op, right }, _ | op == operator ->
      if isSection left then Just right else if isSection right then Just left else Nothing
    _, Just { parameters: [ bound ], body } | Just { left, operator: op, right } <- operation body, op == operator ->
      if isName bound left && not (Array.elem bound (variablesIn right)) then Just right
      else if isName bound right && not (Array.elem bound (variablesIn left)) then Just left
      else Nothing
    _, _ -> Nothing

  isSection expr = case unparen expr of
    ExprSection _ -> true
    _ -> false
