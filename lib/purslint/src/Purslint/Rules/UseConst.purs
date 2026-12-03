module Purslint.Rules.UseConst where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument, printNodeAt, printNodeInPlaceAt)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Binder(..), Expr(..))

-- | Rule: \_ -> y -> const y
-- | Only triggers when the binder is a simple unused variable
useConstRule :: Rule
useConstRule = mkVisitorRule (RuleId "UseConst") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    ExprLambda lambda | hasValue imports "const" ->
      case NEA.toArray lambda.binders of
        -- Only match wildcard binder: \_ -> body
        -- Named unused params like \f -> body are already warned by the compiler
        [BinderWildcard _] ->
            let
              -- `const` takes the body as its argument: parenthesised unless atomic, and a
              -- multi-line body keeps its layout.
              replacement =
                if singleLine lambda.body then "const " <> printArgument lambda.body
                else "const\n" <> power " " bodyCol <> bodyOnItsLine
              bodyCol = max (rangeOf lambda.body).start.column ((rangeOf expr).start.column + 2)
              bodyOnItsLine =
                if printArgument lambda.body == printNodeAt 0 lambda.body then printNodeInPlaceAt bodyCol lambda.body
                else "(" <> printNodeAt (bodyCol + 1) lambda.body <> ")"
            in
              [ LintWarning
                  { ruleId: RuleId "UseConst"
                  , message: WarningMessage "Lambda ignores its argument"
                  , range: rangeOf expr
                  , severity: Refactor
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText replacement
                      , description: SuggestionDescription "\\_ -> y can be simplified to const y"
                        , requiredImports: []
                      }
                  }
              ]
        _ -> []
    _ -> []

  singleLine :: Expr Void -> Boolean
  singleLine e = (rangeOf e).start.line == (rangeOf e).end.line
