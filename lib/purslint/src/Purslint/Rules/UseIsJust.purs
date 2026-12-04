module Purslint.Rules.UseIsJust where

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

-- | Rule: maybe false (const true) -> isJust
useIsJustRule :: Rule
useIsJustRule = mkVisitorRule (RuleId "UseIsJust") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: maybe false (const true)
    ExprApp fnExpr args | isMaybe imports fnExpr ->
      case leading 2 args of
        Just { first: [ falseExpr, constTrueExpr ], rest }
          | isFalse falseExpr && isConstTrue imports constTrueExpr ->
            [ LintWarning
                { ruleId: RuleId "UseIsJust"
                , message: WarningMessage "maybe false (const true) can be simplified to isJust"
                , range: rangeOf expr
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText ("isJust" <> rest)
                    , description: SuggestionDescription "Use isJust instead of maybe false (const true)"
                      , requiredImports: [ importing "Data.Maybe" "isJust" ]
                    }
                }
            ]
        _ -> []
    _ -> []

  isMaybe :: ImportInfo -> Expr Void -> Boolean
  isMaybe imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "maybe" && hasValue imports "maybe"
  isMaybe _ _ = false

  isFalse :: Expr Void -> Boolean
  isFalse (ExprBoolean _ b) = not b
  isFalse _ = false

  isConstTrue :: ImportInfo -> Expr Void -> Boolean
  isConstTrue imports (ExprApp fnExpr args) =
    case fnExpr of
      ExprIdent (QualifiedName { module: Nothing, name: Ident name }) | name == "const" && hasValue imports "const" ->
        case NEA.toArray args of
          [AppTerm trueExpr] -> isTrue trueExpr
          _ -> false
      _ -> false
  isConstTrue imports (ExprParens (Wrapped { value })) = isConstTrue imports value
  isConstTrue _ _ = false

  isTrue :: Expr Void -> Boolean
  isTrue (ExprBoolean _ b) = b
  isTrue _ = false

