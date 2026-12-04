module Purslint.Rules.UseFor where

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

-- | Rule: flip traverse -> for
useForRule :: Rule
useForRule = mkVisitorRule (RuleId "UseFor") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: flip traverse
    ExprApp fnExpr args
      | isFlip imports fnExpr ->
        case leading 1 args of
          Just { first: [ innerExpr ], rest } ->
            checkTraverse imports expr rest (unwrapParens innerExpr)
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  checkTraverse :: ImportInfo -> Expr Void -> String -> Expr Void -> Array LintWarning
  checkTraverse imports fullExpr rest innerExpr =
    case innerExpr of
      ExprIdent (QualifiedName { module: Nothing, name: Ident name })
        | name == "traverse" && hasValue imports "traverse" ->
          [ LintWarning
              { ruleId: RuleId "UseFor"
              , message: WarningMessage "flip traverse can be simplified to for"
              , range: rangeOf fullExpr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText ("for" <> rest)
                  , description: SuggestionDescription "Use for instead of flip traverse"
                    , requiredImports: [ importing "Data.Traversable" "for" ]
                  }
              }
          ]
        | name == "traverse_" && hasValue imports "traverse_" ->
          [ LintWarning
              { ruleId: RuleId "UseFor"
              , message: WarningMessage "flip traverse_ can be simplified to for_"
              , range: rangeOf fullExpr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText ("for_" <> rest)
                  , description: SuggestionDescription "Use for_ instead of flip traverse_"
                    , requiredImports: [ importing "Data.Foldable" "for_" ]
                  }
              }
          ]
      _ -> []

  isFlip :: ImportInfo -> Expr Void -> Boolean
  isFlip imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "flip" && hasValue imports "flip"
  isFlip _ _ = false

