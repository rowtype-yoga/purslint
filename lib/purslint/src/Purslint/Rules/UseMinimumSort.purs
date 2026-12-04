module Purslint.Rules.UseMinimumSort where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: head (sort x) -> minimum x
-- | Also: last (sort x) -> maximum x
useMinimumSortRule :: Rule
useMinimumSortRule = mkVisitorRule (RuleId "UseMinimumSort") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: head (sort x) or last (sort x)
    ExprApp fn args
      | isHead imports fn || isLast imports fn ->
        case NEA.toArray args of
          [AppTerm arg] ->
            case unwrapParens arg of
              ExprApp sortFn sortArgs
                | isSort imports sortFn ->
                  case NEA.toArray sortArgs of
                    [AppTerm innerArg] ->
                      let
                        x = printExpr innerArg
                        isHeadCall = isHead imports fn
                        newFn = if isHeadCall then "minimum" else "maximum"
                        oldPattern = if isHeadCall then "head (sort x)" else "last (sort x)"
                      in
                        [ LintWarning
                            { ruleId: RuleId "UseMinimumSort"
                            , message: WarningMessage $ oldPattern <> " can be simplified to " <> newFn <> " x"
                            , range: rangeOf expr
                            , severity: Warning
                            , suggestion: Just $ Suggestion
                                { replacement: ReplacementText (newFn <> " " <> x)
                                , description: SuggestionDescription $ "Use " <> newFn <> " instead of sorting"
                                  , requiredImports: [ importing "Data.Foldable" newFn ]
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

  isHead :: ImportInfo -> Expr Void -> Boolean
  isHead imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "head" && hasValue imports "head"
  isHead _ _ = false

  isLast :: ImportInfo -> Expr Void -> Boolean
  isLast imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "last" && hasValue imports "last"
  isLast _ _ = false

  isSort :: ImportInfo -> Expr Void -> Boolean
  isSort imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "sort" && hasValue imports "sort"
  isSort _ _ = false

