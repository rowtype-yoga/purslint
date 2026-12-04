module Purslint.Rules.UseHead where

import Prelude

import Purslint.Layout (printArgument)

import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasOp)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), IntValue(..), Operator(..), QualifiedName(..), Wrapped(..))
import Data.Array.NonEmpty as NEA
import Data.Tuple (Tuple(..))

-- | Rule: xs !! 0 -> head xs
useHeadRule :: Rule
useHeadRule = mkVisitorRule (RuleId "UseHead") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: xs !! 0
    -- `!!` from Data.Array or Data.List; `head` comes along with the fix.
    ExprOp lhs ops | hasOp imports "!!" ->
        case NEA.toArray ops of
          [Tuple (QualifiedName { module: Nothing, name: Operator "!!" }) rhs] ->
            if isZeroLiteral (unwrapParens rhs) then
              [ LintWarning
                  { ruleId: RuleId "UseHead"
                  , message: WarningMessage "xs !! 0 can be simplified to head xs"
                  , range: rangeOf expr
                  , severity: Hint
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText ("head " <> printArgument lhs)
                      , description: SuggestionDescription "Use head instead of !! 0"
                        , requiredImports: [ importing "Data.Array" "head" ]
                      }
                  }
              ]
            else []
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isZeroLiteral :: Expr Void -> Boolean
  isZeroLiteral (ExprInt _ (SmallInt 0)) = true
  isZeroLiteral (ExprInt _ (BigInt s)) = s == "0"
  isZeroLiteral _ = false

