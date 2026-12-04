module Purslint.Rules.BooleanSimplify where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasOp)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (Expr(..), Operator(..), QualifiedName(..))

-- | Rule: x == true -> x
-- | Also: x == false -> not x
-- | Also: true == x -> x
-- | Also: false == x -> not x
booleanSimplifyRule :: Rule
booleanSimplifyRule = mkVisitorRule (RuleId "BooleanSimplify") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of

    -- x == true -> x
    ExprOp lhs ops
      | "==" # hasOp imports
      , [ Tuple qn rhs ] <- NEA.toArray ops
      , isEqOp qn
      , rhs # isBoolLit true ->
          [ mkWarning expr (printExpr lhs) "x == true" "x" ]

    -- x == false -> not x
    ExprOp lhs ops
      | "==" # hasOp imports
      , [ Tuple qn rhs ] <- NEA.toArray ops
      , isEqOp qn
      , rhs # isBoolLit false ->
          [ mkWarning expr ("not " <> printExpr lhs) "x == false" "not x" ]

    -- true == x -> x
    ExprOp lhs ops
      | "==" # hasOp imports
      , [ Tuple qn rhs ] <- NEA.toArray ops
      , isEqOp qn
      , lhs # isBoolLit true ->
          [ mkWarning expr (printExpr rhs) "true == x" "x" ]

    -- false == x -> not x
    ExprOp lhs ops
      | "==" # hasOp imports
      , [ Tuple qn rhs ] <- NEA.toArray ops
      , isEqOp qn
      , lhs # isBoolLit false ->
          [ mkWarning expr ("not " <> printExpr rhs) "false == x" "not x" ]
    _ -> []

  mkWarning :: Expr Void -> String -> String -> String -> LintWarning
  mkWarning fullExpr replacement from to =
    LintWarning
      { ruleId: RuleId "BooleanSimplify"
      , message: WarningMessage $ "Redundant comparison: " <> from
      , range: rangeOf fullExpr
      , severity: Warning
      , suggestion: Just $ Suggestion
          { replacement: ReplacementText replacement
          , description: SuggestionDescription $ from <> " can be simplified to " <> to
            , requiredImports: []
          }
      }

  isEqOp :: QualifiedName Operator -> Boolean
  isEqOp (QualifiedName { module: Nothing, name: Operator op }) = op == "=="
  isEqOp _ = false

  isBoolLit :: Boolean -> Expr Void -> Boolean
  isBoolLit expected (ExprBoolean _ val) = val == expected
  isBoolLit _ _ = false

