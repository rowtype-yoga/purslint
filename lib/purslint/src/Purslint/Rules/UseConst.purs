module Purslint.Rules.UseConst where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument, printNodeAt, printNodeInPlaceAt)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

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
        -- Only for a one-line body: `\_ ->` above a block reads better than `const (` around it.
        -- And only for an inert one: PureScript is strict, so `const x` computes `x` at once,
        -- where `\_ -> x` waits for the call; a body that refers to what is being defined
        -- (`parts = { hear: \_ -> Feature parts }`) or does real work must keep waiting.
        [BinderWildcard _] | singleLine lambda.body, inert lambda.body ->
            let
              -- `const` takes the body as its argument: parenthesised unless atomic.
              replacement = "const " <> printArgument lambda.body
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

  -- Literals, constructors and a few fixed Prelude values: nothing to compute, nothing that
  -- could refer back to the definition the lambda sits in.
  inert :: Expr Void -> Boolean
  inert = case _ of
    ExprBoolean _ _ -> true
    ExprInt _ _ -> true
    ExprNumber _ _ -> true
    ExprString _ _ -> true
    ExprChar _ _ -> true
    ExprConstructor _ -> true
    ExprArray (Wrapped { value: Nothing }) -> true
    ExprRecord (Wrapped { value: Nothing }) -> true
    ExprParens (Wrapped { value }) -> inert value
    ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> Array.elem name [ "unit", "mempty" ]
    ExprApp (ExprIdent (QualifiedName { module: Nothing, name: Ident "pure" })) args
      | [ AppTerm argument ] <- NEA.toArray args -> inert argument
    _ -> false
