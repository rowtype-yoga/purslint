module Purslint.Rules.UseAnyFind where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Layout (printArgument)
import Purslint.Match (applied, notParenthesised)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr)

-- | HLint: `isJust (find p xs)` is `any p xs`, and `isNothing (find p xs)` is
-- | `not (any p xs)`.
useAnyFindRule :: Rule
useAnyFindRule = mkVisitorRule (RuleId "UseAnyFind") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case applied "isJust" expr, applied "isNothing" expr of
    Just [ found ], _ | Just text <- anyOf found ->
      [ fixable "UseAnyFind" Hint "isJust (find p xs) is any p xs" (rangeOf expr) text [ importing "Data.Foldable" "any" ] ]
    _, Just [ found ] | Just text <- anyOf found ->
      [ fixable "UseAnyFind" Hint "isNothing (find p xs) is not (any p xs)" (rangeOf expr) ("not (" <> text <> ")") [ importing "Data.Foldable" "any" ] ]
    _, _ -> []

  anyOf found = case applied "find" found of
    Just [ predicate, structure ] -> Just ("any " <> printArgument predicate <> " " <> printArgument structure)
    _ -> Nothing
