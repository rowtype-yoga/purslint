module Purslint.Rules.UseIsNothing where

import Prelude

import Purslint.Match (leading)

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: maybe true (const false) -> isNothing
useIsNothingRule :: Rule
useIsNothingRule = mkVisitorRule (RuleId "UseIsNothing") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: maybe true (const false)
    ExprApp fnExpr args | isMaybe imports fnExpr ->
      case leading 2 args of
        Just { first: [ trueExpr, constFalseExpr ], rest } 
          | isTrue trueExpr && isConstFalse imports constFalseExpr ->
            [ LintWarning
                { ruleId: RuleId "UseIsNothing"
                , message: WarningMessage "maybe true (const false) can be simplified to isNothing"
                , range: rangeOf expr
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText ("isNothing" <> rest)
                    , description: SuggestionDescription "Use isNothing instead of maybe true (const false)"
                      , requiredImports: [ importing "Data.Maybe" "isNothing" ]
                    }
                }
            ]
        _ -> []
    _ -> []

  isMaybe :: ImportInfo -> Expr Void -> Boolean
  isMaybe imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "maybe" && hasValue imports "maybe"
  isMaybe _ _ = false

  isTrue :: Expr Void -> Boolean
  isTrue (ExprBoolean _ b) = b
  isTrue _ = false

  isConstFalse :: ImportInfo -> Expr Void -> Boolean
  isConstFalse imports (ExprApp fnExpr args) =
    case fnExpr of
      ExprIdent (QualifiedName { module: Nothing, name: Ident name }) | name == "const" && hasValue imports "const" ->
        case NEA.toArray args of
          [AppTerm falseExpr] -> isFalse falseExpr
          _ -> false
      _ -> false
  isConstFalse imports (ExprParens (Wrapped { value })) = isConstFalse imports value
  isConstFalse _ _ = false

  isFalse :: Expr Void -> Boolean
  isFalse (ExprBoolean _ b) = not b
  isFalse _ = false

