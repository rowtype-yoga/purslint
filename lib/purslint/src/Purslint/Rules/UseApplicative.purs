module Purslint.Rules.UseApplicative where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue, hasOp)
import Purslint.Layout (printOperand)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Operator(..), QualifiedName(..), Wrapped(..))

-- | Rule: pure f <*> x -> f <$> x
useApplicativeRule :: Rule
useApplicativeRule = mkVisitorRule (RuleId "UseApplicative") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    ExprOp lhs ops
      | hasOp imports "<*>"
      , ExprApp pureExpr args <- unwrapParens lhs
      , isPure imports pureExpr
      , [ AppTerm fExpr ] <- NEA.toArray args
      , [ Tuple (QualifiedName { module: Nothing, name: Operator "<*>" }) xExpr ] <- NEA.toArray ops -> do
          let
            f = printOperand fExpr
            x = printOperand xExpr
          [ LintWarning
              { ruleId: RuleId "UseApplicative"
              , message: WarningMessage "pure f <*> x can be simplified to f <$> x"
              , range: rangeOf expr
              , severity: Hint
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText (f <> " <$> " <> x)
                  , description: SuggestionDescription "Use <$> instead of pure f <*> x"
                    , requiredImports: []
                  }
              }
          ]
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isPure :: ImportInfo -> Expr Void -> Boolean
  isPure imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "pure" && hasValue imports "pure"
  isPure _ _ = false

