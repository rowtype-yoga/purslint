module Purslint.Rules.UseLetForPure where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as String
import Data.Tuple (Tuple(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printNodeAt)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), DoStatement(..), Expr(..), Ident(..), Name(..), Operator(..), QualifiedName(..))

-- | Elements of PureScript Style #131: `x <- pure e` binds nothing effectful; it is
-- | `let x = e`.
useLetForPureRule :: Rule
useLetForPureRule = mkVisitorRule (RuleId "UseLetForPure") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx = case _ of
    ExprDo { statements } | hasValue ctx.imports "pure" -> Array.mapMaybe letForPure (NEA.toArray statements)
    _ -> []

  letForPure = case _ of
    statement@(DoBind (BinderVar (Name { name: Ident name })) _ bound)
      | Just value <- pureArgument bound ->
          Just $ fixable "UseLetForPure" Hint "Binding pure e is a let" (rangeOf statement)
            ("let " <> name <> " = " <> printNodeAt ((rangeOf statement).start.column + String.length ("let " <> name <> " = ")) value)
            []
    _ -> Nothing

  pureArgument = case _ of
    ExprApp (ExprIdent (QualifiedName { module: Nothing, name: Ident "pure" })) args
      | [ AppTerm value ] <- NEA.toArray args -> Just value
    ExprOp (ExprIdent (QualifiedName { module: Nothing, name: Ident "pure" })) operations
      | [ Tuple (QualifiedName { module: Nothing, name: Operator "$" }) value ] <- NEA.toArray operations -> Just value
    _ -> Nothing
