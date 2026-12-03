module Purslint.Rules.UseFieldAccessor where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.String as String
import Data.Tuple (snd)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Binder(..), Expr(..), Ident(..), Label(..), Name(..), QualifiedName(..), Separated(..))
import Data.Maybe (Maybe(..))

-- | Elements of PureScript Style #93: `\item -> item.name` is `_.name`.
useFieldAccessorRule :: Rule
useFieldAccessorRule = mkVisitorRule (RuleId "UseFieldAccessor") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    ExprLambda { binders, body: ExprRecordAccessor { expr: ExprIdent (QualifiedName { module: Nothing, name: Ident used }), path } }
      | [ BinderVar (Name { name: Ident bound }) ] <- NEA.toArray binders
      , bound == used ->
          [ fixable "UseFieldAccessor" Hint "A lambda that only reads a field is a field accessor" (rangeOf expr) ("_." <> labels path) [] ]
    _ -> []

  labels (Separated { head, tail }) = String.joinWith "." (map label (Array.cons head (map snd tail)))

  label (Name { name: Label name }) = name
