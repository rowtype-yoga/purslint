module Purslint.Rules.EtaReduceDecl where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Print (printExpr)
import Purslint.Variables (variablesIn)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), Declaration(..), Expr(..), Guarded(..), Ident(..), Name(..), QualifiedName(..), ValueBindingFields, Where(..), Wrapped(..))

-- | Rule: foo x = bar x -> foo = bar (top-level eta reduction)
etaReduceDeclRule :: Rule
etaReduceDeclRule = mkVisitorRule (RuleId "EtaReduceDecl") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onDecl = checkDecl }

  checkDecl :: Declaration Void -> Array LintWarning
  checkDecl decl = case decl of
    DeclValue vb -> checkValueBinding vb
    _ -> []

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
    , Just (AppTerm (ExprIdent (QualifiedName { name: Ident argName }))) <- Array.last argsArr
    , argName == paramName
    , remainingArgs <- Array.dropEnd 1 argsArr
    , not (Array.elem paramName (variablesIn (withoutLastArgument fn remainingArgs)))
    , newRhs <-
        if Array.null remainingArgs then printExpr fn
        else printExpr fn <> " " <> Array.intercalate " " (map printAppSpine remainingArgs)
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

  printAppSpine :: AppSpine Expr Void -> String
  printAppSpine (AppTerm e) = printExpr e
  printAppSpine (AppType _ _) = "@_"

  -- | The body with its last argument gone: the parameter must not appear in it.
  withoutLastArgument :: Expr Void -> Array (AppSpine Expr Void) -> Expr Void
  withoutLastArgument fn remainingArgs = case NEA.fromArray remainingArgs of
    Just args -> ExprApp fn args
    Nothing -> fn

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e
