module Purslint.Rules.UseOr where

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

-- | Rule: any identity -> or
-- | Also: elem true -> or
useOrRule :: Rule
useOrRule = mkVisitorRule (RuleId "UseOr") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: any identity xs or any id xs
    ExprApp fn args
      | isAny imports fn ->
        case NEA.toArray args of
          [AppTerm predArg] ->
            if isIdentity imports (unwrapParens predArg) then
              [ LintWarning
                  { ruleId: RuleId "UseOr"
                  , message: WarningMessage "any identity can be simplified to or"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText "or"
                      , description: SuggestionDescription "Use or instead of any identity"
                        , requiredImports: [ importing "Data.Foldable" "or" ]
                      }
                  }
              ]
            else []
          [AppTerm predArg, AppTerm xArg] ->
            if isIdentity imports (unwrapParens predArg) then
              let x = printArgument xArg
              in
                [ LintWarning
                    { ruleId: RuleId "UseOr"
                    , message: WarningMessage "any identity xs can be simplified to or xs"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText ("or " <> x)
                        , description: SuggestionDescription "Use or instead of any identity"
                          , requiredImports: [ importing "Data.Foldable" "or" ]
                        }
                    }
                ]
            else []
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isAny :: ImportInfo -> Expr Void -> Boolean
  isAny imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "any" && hasValue imports "any"
  isAny _ _ = false

  isIdentity :: ImportInfo -> Expr Void -> Boolean
  isIdentity imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    (name == "identity" || name == "id") && hasValue imports "identity"
  isIdentity _ _ = false

