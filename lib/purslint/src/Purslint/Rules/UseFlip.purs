module Purslint.Rules.UseFlip where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Match (isName, lambdaOf, notParenthesised)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import Purslint.Variables (variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..))

-- | HLint: `\x y -> f y x` is `flip f`.
useFlipRule :: Rule
useFlipRule = mkVisitorRule (RuleId "UseFlip") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = notParenthesised (checkExpr ctx) }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case lambdaOf expr of
    Just { parameters: [ first, second ], body: ExprApp function args }
      | [ AppTerm a, AppTerm b ] <- NEA.toArray args
      , isName second a && isName first b
      , first /= second
      , not (Array.any (_ `Array.elem` variablesIn function) [ first, second ])
      , hasValue ctx.imports "flip" ->
          [ fixable "UseFlip" Hint "A lambda swapping two arguments is flip" (rangeOf expr) ("flip " <> printArgument function) [] ]
    _ -> []
