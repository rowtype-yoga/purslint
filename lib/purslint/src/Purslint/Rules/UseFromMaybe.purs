module Purslint.Rules.UseFromMaybe where

import Prelude

import Purslint.Match (leading)

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..))

-- | Rule: maybe x id -> fromMaybe x
useFromMaybeRule :: Rule
useFromMaybeRule = mkVisitorRule (RuleId "UseFromMaybe") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: maybe x id
    ExprApp fnExpr args | isMaybe imports fnExpr ->
      case leading 2 args of
        Just { first: [ defaultVal, fn ], rest } | isId imports fn ->
          let defaultText = printArgument defaultVal
          in
            [ LintWarning
                { ruleId: RuleId "UseFromMaybe"
                , message: WarningMessage "maybe x id can be simplified to fromMaybe x"
                , range: rangeOf expr
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText ("fromMaybe " <> defaultText <> rest)
                    , description: SuggestionDescription "Use fromMaybe instead of maybe x id"
                      , requiredImports: [ importing "Data.Maybe" "fromMaybe" ]
                    }
                }
            ]
        _ -> []
    _ -> []

  isMaybe :: ImportInfo -> Expr Void -> Boolean
  isMaybe imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "maybe" && hasValue imports "maybe"
  isMaybe _ _ = false

  isId :: ImportInfo -> Expr Void -> Boolean
  isId imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "identity" && hasValue imports "identity"
  isId _ _ = false

