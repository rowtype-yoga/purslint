module Purslint.Rules.UseMapMaybe where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: catMaybes (map f x) -> mapMaybe f x
useMapMaybeRule :: Rule
useMapMaybeRule = mkVisitorRule (RuleId "UseMapMaybe") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: catMaybes (map f x)
    ExprApp fnExpr args
      | isCatMaybes imports fnExpr ->
        case NEA.toArray args of
          [AppTerm innerExpr] ->
            checkInnerMap imports expr (unwrapParens innerExpr)
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  checkInnerMap :: ImportInfo -> Expr Void -> Expr Void -> Array LintWarning
  checkInnerMap imports fullExpr innerExpr =
    case innerExpr of
      ExprApp mapFn mapArgs | isMap imports mapFn ->
        case NEA.toArray mapArgs of
          [AppTerm fExpr, AppTerm xExpr] ->
            let
              f = printArgument fExpr
              x = printExpr xExpr
            in
              [ LintWarning
                  { ruleId: RuleId "UseMapMaybe"
                  , message: WarningMessage "catMaybes (map f x) can be simplified to mapMaybe f x"
                  , range: rangeOf fullExpr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText ("mapMaybe " <> f <> " " <> x)
                      , description: SuggestionDescription "Use mapMaybe instead of catMaybes composed with map"
                      , requiredImports:
                          [ { moduleName: "Data.Array"
                            , importItem: Just "mapMaybe"
                            , codeText: Just "mapMaybe"
                            , qualifier: Nothing
                            }
                          ]
                      }
                  }
              ]
          _ -> []
      _ -> []

  isCatMaybes :: ImportInfo -> Expr Void -> Boolean
  isCatMaybes imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "catMaybes" && hasValue imports "catMaybes"
  isCatMaybes _ _ = false

  isMap :: ImportInfo -> Expr Void -> Boolean
  isMap imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "map" && hasValue imports "map"
  isMap _ _ = false

