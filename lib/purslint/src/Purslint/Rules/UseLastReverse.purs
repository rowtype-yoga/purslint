module Purslint.Rules.UseLastReverse where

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

-- | Rule: head (reverse x) -> last x
-- | Also: last (reverse x) -> head x
useLastReverseRule :: Rule
useLastReverseRule = mkVisitorRule (RuleId "UseLastReverse") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: head (reverse x) or last (reverse x)
    ExprApp fn args
      | isHead imports fn || isLast imports fn ->
        case NEA.toArray args of
          [AppTerm arg] ->
            case unwrapParens arg of
              ExprApp reverseFn reverseArgs
                | isReverse imports reverseFn ->
                  case NEA.toArray reverseArgs of
                    [AppTerm innerArg] ->
                      let
                        x = printExpr innerArg
                        isHeadCall = isHead imports fn
                        newFn = if isHeadCall then "last" else "head"
                        oldPattern = if isHeadCall then "head (reverse x)" else "last (reverse x)"
                      in
                        [ LintWarning
                            { ruleId: RuleId "UseLastReverse"
                            , message: WarningMessage $ oldPattern <> " can be simplified to " <> newFn <> " x"
                            , range: rangeOf expr
                            , severity: Warning
                            , suggestion: Just $ Suggestion
                                { replacement: ReplacementText (newFn <> " " <> x)
                                , description: SuggestionDescription $ "Use " <> newFn <> " instead"
                                  , requiredImports: [ importing "Data.Array" "last" ]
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

  isReverse :: ImportInfo -> Expr Void -> Boolean
  isReverse imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "reverse" && hasValue imports "reverse"
  isReverse _ _ = false

