module Purslint.Rules.UseJoin where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue, hasOp)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Ident(..), Operator(..), QualifiedName(..))

-- | Rule: x >>= identity -> join x
useJoinRule :: Rule
useJoinRule = mkVisitorRule (RuleId "UseJoin") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: x >>= identity
    ExprOp lhs ops | hasOp imports ">>=" ->
      case NEA.toArray ops of
        [Tuple qn rhs] | isBindOp imports qn && isIdentity imports rhs ->
          let xText = printArgument lhs
          in
            [ LintWarning
                { ruleId: RuleId "UseJoin"
                , message: WarningMessage "Use join instead of >>= identity"
                , range: rangeOf expr
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText ("join " <> xText)
                    , description: SuggestionDescription "x >>= identity can be simplified to join x"
                      , requiredImports: []
                    }
                }
            ]
        _ -> []
    -- Match: identity =<< x
    ExprOp lhs ops | hasOp imports "=<<" && isIdentity imports lhs ->
      case NEA.toArray ops of
        [Tuple qn rhs] | isBindFlipOp imports qn ->
          let xText = printArgument rhs
          in
            [ LintWarning
                { ruleId: RuleId "UseJoin"
                , message: WarningMessage "Use join instead of identity =<<"
                , range: rangeOf expr
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText ("join " <> xText)
                    , description: SuggestionDescription "identity =<< x can be simplified to join x"
                      , requiredImports: []
                    }
                }
            ]
        _ -> []
    _ -> []

  isBindOp :: ImportInfo -> QualifiedName Operator -> Boolean
  isBindOp imports (QualifiedName { module: Nothing, name: Operator op }) = 
    op == ">>=" && hasOp imports ">>="
  isBindOp _ _ = false

  isBindFlipOp :: ImportInfo -> QualifiedName Operator -> Boolean
  isBindFlipOp imports (QualifiedName { module: Nothing, name: Operator op }) = 
    op == "=<<" && hasOp imports "=<<"
  isBindFlipOp _ _ = false

  isIdentity :: ImportInfo -> Expr Void -> Boolean
  isIdentity imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) = 
    (name == "identity" && hasValue imports "identity") || (name == "id" && hasValue imports "id")
  isIdentity _ _ = false

