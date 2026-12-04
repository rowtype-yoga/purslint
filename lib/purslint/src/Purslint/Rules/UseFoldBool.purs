module Purslint.Rules.UseFoldBool where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Operator(..), QualifiedName(..))

-- | Fold simplification rules:
-- | - foldr (&&) true -> and
-- | - foldr (||) false -> or
-- | - foldl (&&) true -> and
-- | - foldl (||) false -> or
useFoldBoolRule :: Rule
useFoldBoolRule = mkVisitorRule (RuleId "UseFoldBool") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: foldr f z or foldl f z
    ExprApp fn args
      | isFoldr imports fn || isFoldl imports fn ->
          case NEA.toArray args of
            [AppTerm opArg, AppTerm initArg] -> checkFoldArgs imports expr fn opArg initArg ""
            [AppTerm opArg, AppTerm initArg, AppTerm foldable] -> checkFoldArgs imports expr fn opArg initArg (" " <> printArgument foldable)
            _ -> []
    _ -> []

  checkFoldArgs :: ImportInfo -> Expr Void -> Expr Void -> Expr Void -> Expr Void -> String -> Array LintWarning
  checkFoldArgs imports fullExpr _fn opArg initArg appliedTo
    -- foldr/foldl (&&) true -> and
    | isAndOp opArg && isTrue initArg && hasValue imports "and" =
        [ mkWarning fullExpr "foldr/foldl (&&) true" "and" appliedTo ]
    -- foldr/foldl (||) false -> or  
    | isOrOp opArg && isFalse initArg && hasValue imports "or" =
        [ mkWarning fullExpr "foldr/foldl (||) false" "or" appliedTo ]
    | otherwise = []

  isFoldr :: ImportInfo -> Expr Void -> Boolean
  isFoldr imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) = 
    name == "foldr" && hasValue imports "foldr"
  isFoldr _ _ = false

  isFoldl :: ImportInfo -> Expr Void -> Boolean
  isFoldl imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) = 
    name == "foldl" && hasValue imports "foldl"
  isFoldl _ _ = false

  isAndOp :: Expr Void -> Boolean
  isAndOp (ExprOpName (QualifiedName { module: Nothing, name: Operator "&&" })) = true
  isAndOp (ExprIdent (QualifiedName { module: Nothing, name: Ident "conj" })) = true
  isAndOp _ = false

  isOrOp :: Expr Void -> Boolean
  isOrOp (ExprOpName (QualifiedName { module: Nothing, name: Operator "||" })) = true
  isOrOp (ExprIdent (QualifiedName { module: Nothing, name: Ident "disj" })) = true
  isOrOp _ = false

  isTrue :: Expr Void -> Boolean
  isTrue (ExprBoolean _ b) = b
  isTrue _ = false

  isFalse :: Expr Void -> Boolean
  isFalse (ExprBoolean _ b) = not b
  isFalse _ = false

  mkWarning :: Expr Void -> String -> String -> String -> LintWarning
  mkWarning fullExpr pattern function appliedTo =
    LintWarning
      { ruleId: RuleId "UseFoldBool"
      , message: WarningMessage $ "Use " <> function <> " instead of " <> pattern
      , range: rangeOf fullExpr
      , severity: Hint
      , suggestion: Just $ Suggestion
          { replacement: ReplacementText (function <> appliedTo)
          , description: SuggestionDescription $ "Replace with " <> function
            , requiredImports: [ importing "Data.Foldable" function ]
          }
      }

