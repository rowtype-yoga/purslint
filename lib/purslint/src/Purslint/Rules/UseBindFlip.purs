module Purslint.Rules.UseBindFlip where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printOperand)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: join (map f x) -> x >>= f
useBindFlipRule :: Rule
useBindFlipRule = mkVisitorRule (RuleId "UseBindFlip") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    ExprApp fnExpr args
      | isJoin imports fnExpr
      , [ AppTerm innerExpr ] <- NEA.toArray args ->
          checkInnerMap imports expr (unwrapParens innerExpr)
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  checkInnerMap :: ImportInfo -> Expr Void -> Expr Void -> Array LintWarning
  checkInnerMap imports fullExpr innerExpr =
    case innerExpr of
      ExprApp mapFn mapArgs
        | isMap imports mapFn
        , [ AppTerm fExpr, AppTerm xExpr ] <- NEA.toArray mapArgs -> do
            let
              f = printOperand fExpr
              x = printOperand xExpr
            [ LintWarning
                { ruleId: RuleId "UseBindFlip"
                , message: WarningMessage "join (map f x) can be simplified to x >>= f"
                , range: rangeOf fullExpr
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText (x <> " >>= " <> f)
                    , description: SuggestionDescription "Use >>= instead of join composed with map"
                      , requiredImports: []
                    }
                }
            ]
      _ -> []

  isJoin :: ImportInfo -> Expr Void -> Boolean
  isJoin = case _, _ of
    imports, ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> name == "join" && hasValue imports "join"
    _, _ -> false

  isMap :: ImportInfo -> Expr Void -> Boolean
  isMap = case _, _ of
    imports, ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> name == "map" && hasValue imports "map"
    _, _ -> false

