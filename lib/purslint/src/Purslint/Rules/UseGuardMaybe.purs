module Purslint.Rules.UseGuardMaybe where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Proper(..), QualifiedName(..), Wrapped(..))

-- | Rule: if c then Just x else Nothing -> guard c $> x
useGuardMaybeRule :: Rule
useGuardMaybeRule = mkVisitorRule (RuleId "UseGuardMaybe") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: if c then Just x else Nothing
    ExprIf { cond, true: trueExpr, false: falseExpr }
      | isJustApp imports (unwrapParens trueExpr)
      , isNothing imports (unwrapParens falseExpr) ->
        case getJustArg (unwrapParens trueExpr) of
          Just xExpr ->
            let
              c = printArgument cond
              x = printArgument xExpr
            in
              [ LintWarning
                  { ruleId: RuleId "UseGuardMaybe"
                  , message: WarningMessage "if c then Just x else Nothing can be simplified"
                  , range: rangeOf expr
                  , severity: Hint
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText ("guard " <> c <> " $> " <> x)
                      , description: SuggestionDescription "Use guard c $> x instead of if-then-else with Maybe"
                        , requiredImports: [ { moduleName: "Control.Alternative", importItem: Just "guard", codeText: Just "guard", qualifier: Nothing } ]
                      }
                  }
              ]
          Nothing -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isJustApp :: ImportInfo -> Expr Void -> Boolean
  isJustApp imports expr = case getJustArg expr of
    Just _ -> hasValue imports "Just"
    Nothing -> false

  -- | `x` from `Just x`.
  getJustArg :: Expr Void -> Maybe (Expr Void)
  getJustArg = case _ of
    ExprApp (ExprConstructor (QualifiedName { name: Proper "Just" })) args
      | [ AppTerm argument ] <- NEA.toArray args -> Just argument
    _ -> Nothing

  isNothing :: ImportInfo -> Expr Void -> Boolean
  isNothing imports = case _ of
    ExprConstructor (QualifiedName { name: Proper "Nothing" }) -> hasValue imports "Nothing"
    _ -> false
