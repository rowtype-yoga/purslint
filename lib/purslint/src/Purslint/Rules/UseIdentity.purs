module Purslint.Rules.UseIdentity where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (hasValue)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Binder(..), Expr(..), Ident(..), Name(..), QualifiedName(..), Wrapped(..))

-- | HLint: `\x -> x` is `identity`. One small step: other rules take it from there, as
-- | `foldMap identity` becoming `fold`.
useIdentityRule :: Rule
useIdentityRule = mkVisitorRule (RuleId "UseIdentity") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprLambda { binders, body }
      | [ BinderVar (Name { name: Ident bound }) ] <- NEA.toArray binders
      , Just returned <- variable body
      , bound == returned
      , hasValue ctx.imports "identity" ->
          [ fixable "UseIdentity" Hint "A lambda that returns its argument is identity" (rangeOf expr) "identity" [] ]
    _ -> []

  variable = case _ of
    ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> Just name
    ExprParens (Wrapped { value }) -> variable value
    _ -> Nothing
