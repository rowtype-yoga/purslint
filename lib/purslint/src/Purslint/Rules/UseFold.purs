module Purslint.Rules.UseFold where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Purslint.Layout (printArgument)
import Purslint.Match (applied, isName, notParenthesised, unparen)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Operator(..), QualifiedName(..))

-- | HLint: folding with `<>` from `mempty` is `fold`.
useFoldRule :: Rule
useFoldRule = mkVisitorRule (RuleId "UseFold") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = notParenthesised checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case Array.findMap (\name -> applied name expr) [ "foldl", "foldr" ] of
    Just [ operator, start ] | appends operator && isName "mempty" start -> fix ""
    Just [ operator, start, structure ] | appends operator && isName "mempty" start -> fix (" " <> printArgument structure)
    _ -> []
    where
    fix rest = [ fixable "UseFold" Hint "Folding with <> from mempty is fold" (rangeOf expr) ("fold" <> rest) [ importing "Data.Foldable" "fold" ] ]

  appends operator = case unparen operator of
    ExprOpName (QualifiedName { module: Nothing, name: Operator "<>" }) -> true
    _ -> false
