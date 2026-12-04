module Purslint.Rules.EtaReduce where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Layout (printNodeAsIs)
import Purslint.Rules.PointFreeRunFn (runnerArity)
import Purslint.Variables (variablesIn)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Ident(..), Name(..), QualifiedName(..), Wrapped(..))

-- | Rule: \x -> f x -> f (eta reduction)
-- | Detects simple lambda functions that can be eta reduced
etaReduceRule :: Rule
etaReduceRule = mkVisitorRule (RuleId "EtaReduce") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    -- Match: \x -> f x
    ExprLambda lambda -> lambda # checkLambda expr
    _ -> []

  checkLambda :: Expr Void -> _ -> Array LintWarning
  checkLambda fullExpr lambda =
    -- Check for single binder that's a simple variable
    case NEA.toArray lambda.binders of
      [ BinderVar (Name { name: Ident paramName }) ] ->
        -- Check if body is f x where x matches the param
        checkBody fullExpr paramName (unwrapParens lambda.body)
      _ -> []

  checkBody :: Expr Void -> String -> Expr Void -> Array LintWarning
  checkBody fullExpr paramName body =
    case body of
      ExprApp fn args -> do
        -- Check if the last argument is just our parameter
        let argsArr = NEA.toArray args
        case Array.last argsArr of
          Just (AppTerm (ExprIdent (QualifiedName { module: Nothing, name: Ident argName })))
            | argName == paramName
            , reduced <- withoutLastArgument fn (Array.dropEnd 1 argsArr)
            -- Anywhere in what is left, inside operators, records and lambdas too.
            , not (Array.elem paramName (variablesIn reduced))
            , not (leavesRunnerShort fn (Array.dropEnd 1 argsArr)) ->
                [ LintWarning
                    { ruleId: RuleId "EtaReduce"
                    , message: WarningMessage "Lambda can be eta reduced"
                    , range: rangeOf fullExpr
                    , severity: Hint
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText (printNodeAsIs reduced)
                        , description: SuggestionDescription $ "\\x -> f x can be simplified to f"
                        , requiredImports: []
                        }
                    }
                ]
          _ -> []
      _ -> []

  withoutLastArgument :: Expr Void -> Array (AppSpine Expr Void) -> Expr Void
  withoutLastArgument fn remainingArgs = case NEA.fromArray remainingArgs of
    Just args -> ExprApp fn args
    Nothing -> fn

  -- `\x -> runFn2 f a x` without `x` would be PointFreeRunFn's partial runner.
  leavesRunnerShort :: Expr Void -> Array (AppSpine Expr Void) -> Boolean
  leavesRunnerShort fn remainingArgs = case fn of
    ExprIdent (QualifiedName { name: Ident name })
      | Just arity <- runnerArity name -> Array.length remainingArgs < arity + 1
    _ -> false

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e
