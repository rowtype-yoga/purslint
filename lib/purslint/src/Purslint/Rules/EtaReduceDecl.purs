module Purslint.Rules.EtaReduceDecl where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Layout (printNodeAsIs)
import Purslint.Rules.PointFreeRunFn (runnerArity)
import Purslint.Variables (variablesIn)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (AppSpine(..), Binder(..), Declaration(..), Expr(..), Guarded(..), Ident(..), Module(..), ModuleBody(..), Name(..), QualifiedName(..), ValueBindingFields, Where(..), Wrapped(..))

-- | Rule: foo x = bar x -> foo = bar (top-level eta reduction). Not for a `runFnN` or
-- | `runEffectFnN` call, which needs all its arguments to be inlined (PointFreeRunFn).
-- | Only a function of one clause: dropping the parameter of one clause among several would
-- | leave them with different numbers of arguments.
etaReduceDeclRule :: Rule
etaReduceDeclRule = mkRule (RuleId "EtaReduceDecl") check
  where
  check :: RuleContext -> Module Void -> Array LintWarning
  check _ctx (Module { body: ModuleBody { decls } }) = Array.concatMap checkValueBinding singleClauses
    where
    bindings = Array.mapMaybe valueBinding decls
    singleClauses = Array.filter (\vb -> Array.length (Array.filter (sameName vb) bindings) == 1) bindings
    sameName a b = nameOf a == nameOf b
    nameOf vb = case vb.name of
      Name { name: Ident name } -> name

  valueBinding = case _ of
    DeclValue vb -> Just vb
    _ -> Nothing

  checkValueBinding :: ValueBindingFields Void -> Array LintWarning
  checkValueBinding vb =
    -- Check for pattern: foo x = expr x (single binder, unconditional)
    case vb.guarded of
      Unconditional _ (Where { expr, bindings: Nothing }) ->
        unwrapParens expr # checkEtaReducible vb.binders
      _ -> []

  checkEtaReducible :: Array (Binder Void) -> Expr Void -> Array LintWarning
  checkEtaReducible binders body
    | Just lastBinder@(BinderVar (Name { name: Ident paramName })) <- Array.last binders
    , ExprApp fn args <- body
    , argsArr <- NEA.toArray args
    , Just (AppTerm (ExprIdent (QualifiedName { module: Nothing, name: Ident argName }))) <- Array.last argsArr
    , argName == paramName
    , remainingArgs <- Array.dropEnd 1 argsArr
    , reduced <- withoutLastArgument fn remainingArgs
    , not (Array.elem paramName (variablesIn reduced))
    , not (leavesRunnerShort fn remainingArgs)
    -- The rest of the body stays as it was written, line for line: only the parameter and
    -- the last argument go.
    , newRhs <- printNodeAsIs reduced
    , fullRange <- { start: (rangeOf lastBinder).start, end: (rangeOf body).end } =
        [ LintWarning
            { ruleId: RuleId "EtaReduceDecl"
            , message: WarningMessage "Declaration can be eta reduced"
            , range: fullRange
            , severity: Hint
            , suggestion: Just $ Suggestion
                { replacement: ReplacementText ("= " <> newRhs)
                , description: SuggestionDescription "Remove redundant parameter"
                , requiredImports: []
                }
            }
        ]
    | otherwise = []

  -- `runFn2 f a b` without `b` would be PointFreeRunFn's partial runner: keep it whole.
  leavesRunnerShort :: Expr Void -> Array (AppSpine Expr Void) -> Boolean
  leavesRunnerShort fn remainingArgs = case fn of
    ExprIdent (QualifiedName { module: Nothing, name: Ident name })
      | Just arity <- runnerArity name -> Array.length remainingArgs < arity + 1
    _ -> false

  -- | The body with its last argument gone: the parameter must not appear in it.
  withoutLastArgument :: Expr Void -> Array (AppSpine Expr Void) -> Expr Void
  withoutLastArgument fn remainingArgs = case NEA.fromArray remainingArgs of
    Just args -> ExprApp fn args
    Nothing -> fn

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e
