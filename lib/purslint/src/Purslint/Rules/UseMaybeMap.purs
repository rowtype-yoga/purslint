module Purslint.Rules.UseMaybeMap where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument, printNodeAt)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Ident(..), Operator(..), Proper(..), QualifiedName(..), Wrapped(..))

-- | Rule: maybe Nothing (Just <<< f) -> map f
useMaybeMapRule :: Rule
useMaybeMapRule = mkVisitorRule (RuleId "UseMaybeMap") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: maybe Nothing (Just <<< f) or maybe Nothing (\x -> Just (f x))
    ExprApp fnExpr args
      | isMaybe imports fnExpr ->
        case NEA.toArray args of
          [AppTerm nothingExpr, AppTerm fnArg]
            | isNothing imports (unwrapParens nothingExpr) ->
              checkJustComposition imports expr (unwrapParens fnArg) ""
          [AppTerm nothingExpr, AppTerm fnArg, AppTerm maybeArg]
            | isNothing imports (unwrapParens nothingExpr) ->
              checkJustComposition imports expr (unwrapParens fnArg) (" " <> printArgument maybeArg)
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  -- | `Just <<< f` becomes `map f`, `\x -> Just e` becomes `map (\x -> e)`.
  checkJustComposition :: ImportInfo -> Expr Void -> Expr Void -> String -> Array LintWarning
  checkJustComposition imports fullExpr fnExpr appliedTo = case mapped of
    Just mapping | hasValue imports "map" ->
      [ LintWarning
          { ruleId: RuleId "UseMaybeMap"
          , message: WarningMessage "maybe Nothing (Just <<< f) is map f"
          , range: rangeOf fullExpr
          , severity: Warning
          , suggestion: Just $ Suggestion
              { replacement: ReplacementText (mapping <> appliedTo)
              , description: SuggestionDescription "Use map instead of maybe Nothing (Just <<< f)"
              , requiredImports: []
              }
          }
      ]
    _ -> []
    where
    mapped = case fnExpr of
      ExprOp justExpr operations
        | isJust justExpr
        , [ Tuple (QualifiedName { module: Nothing, name: Operator "<<<" }) f ] <- NEA.toArray operations ->
            Just ("map " <> printArgument f)
      ExprLambda lambda
        | [ BinderVar _ ] <- NEA.toArray lambda.binders
        , ExprApp justExpr args <- lambda.body
        , isJust justExpr
        , [ AppTerm body ] <- NEA.toArray args
        , singleLine fnExpr ->
            Just ("map (\\" <> printNodeAt 0 (NEA.head lambda.binders) <> " -> " <> printNodeAt 0 body <> ")")
      _ -> Nothing

  isJust :: Expr Void -> Boolean
  isJust = case _ of
    ExprConstructor (QualifiedName { name: Proper "Just" }) -> true
    _ -> false

  singleLine :: Expr Void -> Boolean
  singleLine e = (rangeOf e).start.line == (rangeOf e).end.line

  isMaybe :: ImportInfo -> Expr Void -> Boolean
  isMaybe imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "maybe" && hasValue imports "maybe"
  isMaybe _ _ = false

  isNothing :: ImportInfo -> Expr Void -> Boolean
  isNothing imports = case _ of
    ExprConstructor (QualifiedName { name: Proper "Nothing" }) -> hasValue imports "Nothing"
    _ -> false
