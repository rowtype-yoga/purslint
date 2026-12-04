module Purslint.Rules.FilterFusion where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Purslint.Imports (hasOp)
import Purslint.Layout (printArgument)
import Purslint.Match (applied, notParenthesised, singleLine)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import Purslint.Variables (variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr)

-- | HLint: `filter p (filter q xs)` walks the structure twice;
-- | `filter (\x -> q x && p x) xs` walks it once.
filterFusionRule :: Rule
filterFusionRule = mkVisitorRule (RuleId "FilterFusion") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = notParenthesised (checkExpr ctx) }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case applied "filter" expr of
    Just [ outer, inner ]
      | Just [ first, structure ] <- applied "filter" inner
      , hasOp ctx.imports "&&"
      , singleLine expr ->
          [ fixable "FilterFusion" Hint "Two filters in a row are one filter with &&" (rangeOf expr)
              ("filter (\\" <> fresh <> " -> " <> printArgument first <> " " <> fresh <> " && " <> printArgument outer <> " " <> fresh <> ") " <> printArgument structure)
              []
          ]
      where
      used = variablesIn first <> variablesIn outer
      fresh = case Array.find (\name -> not (Array.elem name used)) [ "x", "y", "z", "item", "element" ] of
        Just name -> name
        Nothing -> "filtered"
    _ -> []
