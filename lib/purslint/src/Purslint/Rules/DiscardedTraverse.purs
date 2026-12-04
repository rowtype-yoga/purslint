module Purslint.Rules.DiscardedTraverse where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable, importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Operator(..), QualifiedName(..), Wrapped(..))

-- | Elements of PureScript Style #77: `void (traverse f xs)` builds a structure only to
-- | throw it away; `traverse_ f xs` doesn't. Likewise `for` and `for_`, `sequence` and
-- | `sequence_`.
discardedTraverseRule :: Rule
discardedTraverseRule = mkVisitorRule (RuleId "DiscardedTraverse") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case discarded expr of
    Just (ExprApp (ExprIdent (QualifiedName { module: Nothing, name: Ident function })) args)
      | Array.elem function [ "traverse", "for", "sequence" ]
      , hasValue ctx.imports "void"
      , Just terms <- traverse term (NEA.toArray args) ->
          [ fixable "DiscardedTraverse" Hint ("void (" <> function <> " …) is " <> function <> "_ …") (rangeOf expr)
              (String.joinWith " " (Array.cons (function <> "_") (map printArgument terms)))
              [ importing "Data.Foldable" (function <> "_") ]
          ]
    _ -> []

  discarded = case _ of
    ExprApp (ExprIdent (QualifiedName { module: Nothing, name: Ident "void" })) args
      | [ AppTerm value ] <- NEA.toArray args -> Just (unwrapParens value)
    ExprOp (ExprIdent (QualifiedName { module: Nothing, name: Ident "void" })) operations
      | [ Tuple (QualifiedName { module: Nothing, name: Operator "$" }) value ] <- NEA.toArray operations -> Just value
    _ -> Nothing

  unwrapParens = case _ of
    ExprParens (Wrapped { value }) -> unwrapParens value
    value -> value

  term = case _ of
    AppTerm value -> Just value
    AppType _ _ -> Nothing
