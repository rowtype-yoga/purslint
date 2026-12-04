module Purslint.Rules.UseAll where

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

-- | Rule: and (map f x) -> all f x
useAllRule :: Rule
useAllRule = mkVisitorRule (RuleId "UseAll") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: and (map f x)
    ExprApp fnExpr args | isAnd imports fnExpr ->
      case NEA.toArray args of
        [AppTerm innerExpr] ->
          case unwrapParens innerExpr of
            ExprApp mapFn mapArgs | isMapLike imports mapFn ->
              case NEA.toArray mapArgs of
                [AppTerm fExpr, AppTerm xExpr] ->
                  let 
                    fText = printArgument fExpr
                    xText = printExpr xExpr
                  in
                    [ LintWarning
                        { ruleId: RuleId "UseAll"
                        , message: WarningMessage "Use all instead of and (map f x)"
                        , range: rangeOf expr
                        , severity: Warning
                        , suggestion: Just $ Suggestion
                            { replacement: ReplacementText ("all " <> fText <> " " <> xText)
                            , description: SuggestionDescription "and (map f x) can be simplified to all f x"
                              , requiredImports: [ importing "Data.Foldable" "all" ]
                            }
                        }
                    ]
                _ -> []
            _ -> []
        _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isAnd :: ImportInfo -> Expr Void -> Boolean
  isAnd imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) = 
    name == "and" && hasValue imports "and"
  isAnd _ _ = false

  isMapLike :: ImportInfo -> Expr Void -> Boolean
  isMapLike imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) = 
    name == "map" && hasValue imports "map"
  isMapLike _ _ = false

