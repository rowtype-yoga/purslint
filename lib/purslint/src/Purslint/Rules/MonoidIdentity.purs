module Purslint.Rules.MonoidIdentity where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue, hasOp)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Ident(..), Operator(..), QualifiedName(..))

-- | Rule: mempty <> x -> x
-- | Also: x <> mempty -> x
monoidIdentityRule :: Rule
monoidIdentityRule = mkVisitorRule (RuleId "MonoidIdentity") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: mempty <> x or x <> mempty
    ExprOp lhs ops | hasOp imports "<>" ->
      case NEA.toArray ops of
        [Tuple (QualifiedName { module: Nothing, name: Operator op }) rhs] | op == "<>" ->
          if isMempty imports lhs then
            let rhsText = printExpr rhs
            in
              [ LintWarning
                  { ruleId: RuleId "MonoidIdentity"
                  , message: WarningMessage "mempty <> x is redundant"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText rhsText
                      , description: SuggestionDescription "mempty <> x can be simplified to x (Monoid left identity)"
                        , requiredImports: []
                      }
                  }
              ]
          else if isMempty imports rhs then
            let lhsText = printExpr lhs
            in
              [ LintWarning
                  { ruleId: RuleId "MonoidIdentity"
                  , message: WarningMessage "x <> mempty is redundant"
                  , range: rangeOf expr
                  , severity: Warning
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText lhsText
                      , description: SuggestionDescription "x <> mempty can be simplified to x (Monoid right identity)"
                        , requiredImports: []
                      }
                  }
              ]
          else []
        _ -> []
    _ -> []

  isMempty :: ImportInfo -> Expr Void -> Boolean
  isMempty imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "mempty" && hasValue imports "mempty"
  isMempty _ _ = false

