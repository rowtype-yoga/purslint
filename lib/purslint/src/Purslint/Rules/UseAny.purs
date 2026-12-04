module Purslint.Rules.UseAny where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: or (map f x) -> any f x
useAnyRule :: Rule
useAnyRule = mkVisitorRule (RuleId "UseAny") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    ExprApp fnExpr args
      | isOr imports fnExpr
      , [ AppTerm innerExpr ] <- NEA.toArray args
      , ExprApp mapFn mapArgs <- unwrapParens innerExpr
      , isMapLike imports mapFn
      , [ AppTerm fExpr, AppTerm xExpr ] <- NEA.toArray mapArgs -> do
          let fText = printArgument fExpr
          let xText = printExpr xExpr
          [ LintWarning
              { ruleId: RuleId "UseAny"
              , message: WarningMessage "Use any instead of or (map f x)"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText ("any " <> fText <> " " <> xText)
                  , description: SuggestionDescription "or (map f x) can be simplified to any f x"
                    , requiredImports: [ importing "Data.Foldable" "any" ]
                  }
              }
          ]
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isOr :: ImportInfo -> Expr Void -> Boolean
  isOr imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "or" && hasValue imports "or"
  isOr _ _ = false

  isMapLike :: ImportInfo -> Expr Void -> Boolean
  isMapLike = case _, _ of
    imports, (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) -> name == "map" && hasValue imports "map"
    _, _ -> false

