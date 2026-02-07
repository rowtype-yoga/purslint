module Purslint.Plugin.React.Rules.TopLevelComponentOnly where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Data.Void (Void)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapModule)
import PureScript.CST.Types (AppSpine(..), Declaration(..), DoStatement(..), Expr(..), Guarded(..), Ident(..), LetBinding(..), Module, QualifiedName(..), ValueBindingFields, Where(..), Wrapped(..))

topLevelComponentOnlyRule :: Rule
topLevelComponentOnlyRule = mkRule (RuleId "TopLevelComponentOnly") run
  where
  run :: _ -> Module Void -> Array LintWarning
  run _ mod = foldMapModule visitor mod
    where
    visitor = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case decl of
    DeclValue vb -> checkValueBinding vb
    _ -> []

  checkValueBinding :: ValueBindingFields Void -> Array LintWarning
  checkValueBinding vb = case vb.guarded of
    Unconditional _ (Where { expr, bindings }) ->
      let whereWarnings = case bindings of
            Just (Tuple _ bs) -> foldMap checkWhereBindings (NEA.toArray bs)
            Nothing -> []
      in checkExprForNestedComponent false expr <> whereWarnings
    _ -> []

  checkWhereBindings :: LetBinding Void -> Array LintWarning
  checkWhereBindings (LetBindingName vb) = case vb.guarded of
    Unconditional _ (Where { expr }) ->
      checkExprForNestedComponent false expr
    _ -> []
  checkWhereBindings _ = []

  checkExprForNestedComponent :: Boolean -> Expr Void -> Array LintWarning
  checkExprForNestedComponent isNested expr = case expr of
    ExprApp fn _
      | isComponentIdent fn ->
          if isNested
            then [ makeWarning expr ]
            else []

    ExprDo doExpr ->
      foldMap (checkDoStmt true) (NEA.toArray doExpr.statements)

    ExprLet letIn ->
      foldMap (checkLetBinding true) (NEA.toArray letIn.bindings) <>
      checkExprForNestedComponent true letIn.body

    ExprLambda lambda ->
      checkExprForNestedComponent true lambda.body

    ExprCase caseOf ->
      foldMap checkCaseBranch (NEA.toArray caseOf.branches)

    ExprApp fn args ->
      checkExprForNestedComponent isNested fn <>
      foldMap (checkAppSpine isNested) (NEA.toArray args)

    ExprParens (Wrapped { value }) -> checkExprForNestedComponent isNested value

    _ -> []

  checkCaseBranch :: Tuple _ (Guarded Void) -> Array LintWarning
  checkCaseBranch (Tuple _ guarded) = case guarded of
    Unconditional _ (Where { expr }) -> checkExprForNestedComponent true expr
    _ -> []

  checkAppSpine :: Boolean -> AppSpine Expr Void -> Array LintWarning
  checkAppSpine isNested (AppTerm expr) = checkExprForNestedComponent isNested expr
  checkAppSpine _ _ = []

  checkDoStmt :: Boolean -> DoStatement Void -> Array LintWarning
  checkDoStmt isNested stmt = case stmt of
    DoLet _ bindings ->
      foldMap (checkLetBinding isNested) (NEA.toArray bindings)
    DoDiscard expr ->
      checkExprForNestedComponent isNested expr
    DoBind _ _ expr ->
      checkExprForNestedComponent isNested expr
    DoError _ -> []

  checkLetBinding :: Boolean -> LetBinding Void -> Array LintWarning
  checkLetBinding isNested (LetBindingName vb) = case vb.guarded of
    Unconditional _ (Where { expr }) ->
      checkExprForNestedComponent isNested expr
    _ -> []
  checkLetBinding _ _ = []

  isComponentIdent :: Expr Void -> Boolean
  isComponentIdent (ExprIdent (QualifiedName { name: Ident name })) =
    name == "component"
  isComponentIdent _ = false

  makeWarning :: Expr Void -> LintWarning
  makeWarning expr =
    LintWarning
      { ruleId: RuleId "TopLevelComponentOnly"
      , message: WarningMessage "Yoga.React.component must only be used at the top-level. Using it inside a function or component will recreate the component on every call, breaking React's identity and losing state."
      , range: rangeOf expr
      , severity: Error
      , suggestion: Nothing
      }
