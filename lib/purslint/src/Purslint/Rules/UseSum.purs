module Purslint.Rules.UseSum where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), IntValue(..), Operator(..), QualifiedName(..), Wrapped(..))

-- | HLint: `foldl (+) 0` is `sum`, `foldl (*) 1` is `product` (and likewise `foldr`).
useSumRule :: Rule
useSumRule = mkVisitorRule (RuleId "UseSum") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprApp (ExprIdent (QualifiedName { module: Nothing, name: Ident fold })) args
      | Array.elem fold [ "foldl", "foldr" ]
      , hasValue ctx.imports fold
      , Just { operator, start, appliedTo } <- arguments (NEA.toArray args)
      , Just function <- folded (unwrapParens operator) start ->
          [ fixable "UseSum" Hint (fold <> " with " <> function <> "'s operator and unit is " <> function) (rangeOf expr)
              (function <> appliedTo)
              [ importing "Data.Foldable" function ]
          ]
    _ -> []

  folded operator start = case operator, start of
    ExprOpName (QualifiedName { module: Nothing, name: Operator "+" }), ExprInt _ (SmallInt 0) -> Just "sum"
    ExprOpName (QualifiedName { module: Nothing, name: Operator "*" }), ExprInt _ (SmallInt 1) -> Just "product"
    _, _ -> Nothing

  arguments = case _ of
    [ AppTerm operator, AppTerm start ] -> Just { operator, start, appliedTo: "" }
    [ AppTerm operator, AppTerm start, AppTerm structure ] -> Just { operator, start, appliedTo: " " <> printArgument structure }
    _ -> Nothing

  unwrapParens = case _ of
    ExprParens (Wrapped { value }) -> unwrapParens value
    value -> value
