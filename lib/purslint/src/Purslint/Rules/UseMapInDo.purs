module Purslint.Rules.UseMapInDo where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (hasValue)
import Purslint.Layout (printArgument)
import Purslint.Match (applied, isName, operation, singleLine, unparen)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), fixable)
import Purslint.Variables (variablesIn)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), DoStatement(..), Expr(..), Ident(..), Name(..))

-- | HLint and Elements of PureScript Style #34: `do x <- m; pure (f x)` is `f <$> m`.
useMapInDoRule :: Rule
useMapInDoRule = mkVisitorRule (RuleId "UseMapInDo") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx }

  checkExpr :: RuleContext -> Expr Void -> Array LintWarning
  checkExpr ctx expr = case expr of
    ExprDo { statements }
      | [ DoBind (BinderVar (Name { name: Ident bound })) _ action, DoDiscard result ] <- NEA.toArray statements
      , hasValue ctx.imports "pure"
      , Just value <- pureArgument result
      , Just function <- appliedTo bound (unparen value)
      , singleLine action ->
          [ fixable "UseMapInDo" Hint "Binding only to pure (f x) is a map: f <$> m" (rangeOf expr) (function <> " <$> " <> printArgument action) [] ]
    _ -> []

  pureArgument result = case applied "pure" result of
    Just [ value ] -> Just value
    _ -> case operation result of
      Just { left, operator: "$", right } | isName "pure" left -> Just right
      _ -> Nothing

  -- `f a x` with `x` only as its last argument gives `f a`.
  appliedTo bound value = case value of
    ExprApp function args
      | Just (AppTerm last) <- Array.last (NEA.toArray args)
      , isName bound last
      , rest <- Array.dropEnd 1 (NEA.toArray args)
      , not (Array.elem bound (variablesIn function))
      , Array.all (notMentioning bound) rest
      , singleLine value ->
          Just (printExpr function <> Array.foldMap (\arg -> " " <> printSpine arg) rest)
    _ -> Nothing

  notMentioning bound = case _ of
    AppTerm term -> not (Array.elem bound (variablesIn term))
    AppType _ _ -> false

  printSpine = case _ of
    AppTerm term -> printArgument term
    AppType _ _ -> ""
