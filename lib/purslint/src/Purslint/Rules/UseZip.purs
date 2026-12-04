module Purslint.Rules.UseZip where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importingAlongside)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Proper(..), QualifiedName(..), Wrapped(..))

-- | Rule: zipWith Tuple -> zip
useZipRule :: Rule
useZipRule = mkVisitorRule (RuleId "UseZip") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: zipWith Tuple xs ys
    ExprApp fn args
      | isZipWith imports fn ->
        case NEA.toArray args of
          [AppTerm fArg] ->
            if isTupleCtor (unwrapParens fArg) then
              [ LintWarning
                  { ruleId: RuleId "UseZip"
                  , message: WarningMessage "zipWith Tuple can be simplified to zip"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText "zip"
                      , description: SuggestionDescription "Use zip instead of zipWith Tuple"
                        , requiredImports: [ importingAlongside imports.origins "zipWith" "Data.Array" "zip" ]
                      }
                  }
              ]
            else []
          [AppTerm fArg, AppTerm xArg] ->
            if isTupleCtor (unwrapParens fArg) then
              let x = printArgument xArg
              in
                [ LintWarning
                    { ruleId: RuleId "UseZip"
                    , message: WarningMessage "zipWith Tuple can be simplified to zip"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText ("zip " <> x)
                        , description: SuggestionDescription "Use zip instead of zipWith Tuple"
                          , requiredImports: [ importingAlongside imports.origins "zipWith" "Data.Array" "zip" ]
                        }
                    }
                ]
            else []
          [AppTerm fArg, AppTerm xArg, AppTerm yArg] ->
            if isTupleCtor (unwrapParens fArg) then
              let
                x = printArgument xArg
                y = printExpr yArg
              in
                [ LintWarning
                    { ruleId: RuleId "UseZip"
                    , message: WarningMessage "zipWith Tuple xs ys can be simplified to zip xs ys"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText ("zip " <> x <> " " <> y)
                        , description: SuggestionDescription "Use zip instead of zipWith Tuple"
                          , requiredImports: [ importingAlongside imports.origins "zipWith" "Data.Array" "zip" ]
                        }
                    }
                ]
            else []
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isZipWith :: ImportInfo -> Expr Void -> Boolean
  isZipWith imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "zipWith" && hasValue imports "zipWith"
  isZipWith _ _ = false

  isTupleCtor :: Expr Void -> Boolean
  isTupleCtor (ExprConstructor (QualifiedName { name: Proper "Tuple" })) = true
  isTupleCtor (ExprIdent (QualifiedName { module: Nothing, name: Ident "Tuple" })) = true
  isTupleCtor _ = false

