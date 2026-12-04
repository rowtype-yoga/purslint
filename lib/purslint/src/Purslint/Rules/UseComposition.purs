module Purslint.Rules.UseComposition where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.String as String
import Purslint.Match (isName, lambdaOf, notParenthesised, singleLine, unparen)
import Purslint.Layout (printOperand)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import Purslint.Variables (variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..))

-- | HLint: `\x -> f (g x)` is `f <<< g`; deeper nesting gives a longer chain.
useCompositionRule :: Rule
useCompositionRule = mkVisitorRule (RuleId "UseComposition") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case lambdaOf expr of
    Just { parameters: [ bound ], body }
      | functions <- chain bound body
      , Array.length functions >= 2
      , singleLine expr ->
          [ fixable "UseComposition" Hint "A lambda applying functions one after another is their composition" (rangeOf expr)
              (String.joinWith " <<< " (map printOperand functions)) []
          ]
    _ -> []

  -- `f (g x)` gives [f, g]; empty unless x appears only at the innermost spot.
  chain bound expr = case unparen expr of
    ExprApp function args
      | [ AppTerm argument ] <- NEA.toArray args
      , not (Array.elem bound (variablesIn function)) ->
          if isName bound argument then [ function ]
          else case chain bound argument of
            [] -> []
            inner -> Array.cons function inner
    _ -> []
