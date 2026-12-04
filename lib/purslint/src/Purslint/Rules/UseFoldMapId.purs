module Purslint.Rules.UseFoldMapId where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: foldMap identity -> fold
useFoldMapIdRule :: Rule
useFoldMapIdRule = mkVisitorRule (RuleId "UseFoldMapId") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: foldMap identity xs
    ExprApp fn args
      | isFoldMap imports fn ->
        case NEA.toArray args of
          [AppTerm predArg] ->
            if isIdentity imports (unwrapParens predArg) then
              [ LintWarning
                  { ruleId: RuleId "UseFoldMapId"
                  , message: WarningMessage "foldMap identity can be simplified to fold"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText "fold"
                      , description: SuggestionDescription "Use fold instead of foldMap identity"
                        , requiredImports: [ importing "Data.Foldable" "fold" ]
                      }
                  }
              ]
            else []
          [AppTerm predArg, AppTerm xArg] ->
            if isIdentity imports (unwrapParens predArg) then
              let x = printArgument xArg
              in
                [ LintWarning
                    { ruleId: RuleId "UseFoldMapId"
                    , message: WarningMessage "foldMap identity xs can be simplified to fold xs"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText ("fold " <> x)
                        , description: SuggestionDescription "Use fold instead of foldMap identity"
                          , requiredImports: [ importing "Data.Foldable" "fold" ]
                        }
                    }
                ]
            else []
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isFoldMap :: ImportInfo -> Expr Void -> Boolean
  isFoldMap imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "foldMap" && hasValue imports "foldMap"
  isFoldMap _ _ = false

  isIdentity :: ImportInfo -> Expr Void -> Boolean
  isIdentity imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    (name == "identity" || name == "id") && hasValue imports "identity"
  isIdentity _ _ = false

