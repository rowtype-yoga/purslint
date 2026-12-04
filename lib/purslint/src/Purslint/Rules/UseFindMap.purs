module Purslint.Rules.UseFindMap where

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

-- | Rule: head (mapMaybe f x) -> findMap f x
useFindMapRule :: Rule
useFindMapRule = mkVisitorRule (RuleId "UseFindMap") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: head (mapMaybe f x)
    ExprApp fnExpr args
      | isHead imports fnExpr ->
        case NEA.toArray args of
          [AppTerm innerExpr] ->
            checkMapMaybe imports expr (unwrapParens innerExpr)
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  checkMapMaybe :: ImportInfo -> Expr Void -> Expr Void -> Array LintWarning
  checkMapMaybe imports fullExpr innerExpr =
    case innerExpr of
      ExprApp mapMaybeFn mapMaybeArgs | isMapMaybe imports mapMaybeFn ->
        case NEA.toArray mapMaybeArgs of
          [AppTerm fExpr, AppTerm xExpr] ->
            let
              f = printArgument fExpr
              x = printExpr xExpr
            in
              [ LintWarning
                  { ruleId: RuleId "UseFindMap"
                  , message: WarningMessage "head (mapMaybe f x) can be simplified to findMap f x"
                  , range: rangeOf fullExpr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText ("findMap " <> f <> " " <> x)
                      , description: SuggestionDescription "Use findMap instead of head composed with mapMaybe"
                      , requiredImports:
                          [ { moduleName: "Data.Array"
                            , importItem: Just "findMap"
                            , codeText: Just "findMap"
                            , qualifier: Nothing
                            }
                          ]
                      }
                  }
              ]
          _ -> []
      _ -> []

  isHead :: ImportInfo -> Expr Void -> Boolean
  isHead imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "head" && hasValue imports "head"
  isHead _ _ = false

  isMapMaybe :: ImportInfo -> Expr Void -> Boolean
  isMapMaybe imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "mapMaybe" && hasValue imports "mapMaybe"
  isMapMaybe _ _ = false

