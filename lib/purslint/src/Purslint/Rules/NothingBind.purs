module Purslint.Rules.NothingBind where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasOp)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Ident(..), Operator(..), Proper(..), QualifiedName(..), Wrapped(..))

-- | Rule: Nothing >>= f -> Nothing
-- | Also: f =<< Nothing -> Nothing
nothingBindRule :: Rule
nothingBindRule = mkVisitorRule (RuleId "NothingBind") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: Nothing >>= f
    ExprOp lhs ops
      | hasOp imports ">>=" ->
        case NEA.toArray ops of
          [Tuple (QualifiedName { module: Nothing, name: Operator ">>=" }) _rhs] ->
            if isNothing (unwrapParens lhs) then
              [ LintWarning
                  { ruleId: RuleId "NothingBind"
                  , message: WarningMessage "Nothing >>= f is always Nothing"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText "Nothing"
                      , description: SuggestionDescription "Simplify Nothing >>= f to Nothing"
                        , requiredImports: []
                      }
                  }
              ]
            else []
          [Tuple (QualifiedName { module: Nothing, name: Operator "=<<" }) rhs] ->
            if isNothing (unwrapParens rhs) then
              [ LintWarning
                  { ruleId: RuleId "NothingBind"
                  , message: WarningMessage "f =<< Nothing is always Nothing"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText "Nothing"
                      , description: SuggestionDescription "Simplify f =<< Nothing to Nothing"
                        , requiredImports: []
                      }
                  }
              ]
            else []
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isNothing :: Expr Void -> Boolean
  isNothing (ExprIdent (QualifiedName { module: Nothing, name: Ident "Nothing" })) = true
  isNothing (ExprConstructor (QualifiedName { name: Proper "Nothing" })) = true
  isNothing _ = false

