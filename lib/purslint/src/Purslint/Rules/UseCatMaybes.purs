module Purslint.Rules.UseCatMaybes where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Match (applied, isName, notParenthesised)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importingAlongside)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr)

-- | HLint: `mapMaybe identity` is `catMaybes`. Only where catMaybes is already in scope,
-- | since it lives in the same module as whichever mapMaybe is used.
useCatMaybesRule :: Rule
useCatMaybesRule = mkVisitorRule (RuleId "UseCatMaybes") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = notParenthesised (checkExpr ctx) }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case applied "mapMaybe" expr of
    Just [ function ] | isName "identity" function ->
      [ fixable "UseCatMaybes" Hint "mapMaybe identity is catMaybes" (rangeOf expr) "catMaybes" [ catMaybes ] ]
    Just [ function, structure ] | isName "identity" function ->
      [ fixable "UseCatMaybes" Hint "mapMaybe identity is catMaybes" (rangeOf expr) ("catMaybes " <> printArgument structure) [ catMaybes ] ]
    _ -> []
    where
    -- From wherever this mapMaybe came: a list's brings a list's catMaybes.
    catMaybes = importingAlongside ctx.imports.origins "mapMaybe" "Data.Array" "catMaybes"
