module Purslint.Rules.UseElemIndex where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue, hasOp)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Ident(..), Name(..), Operator(..), QualifiedName(..), Wrapped(..))

-- | Rule: findIndex (== a) -> elemIndex a
-- | Also: findIndex (\x -> x == a) -> elemIndex a
useElemIndexRule :: Rule
useElemIndexRule = mkVisitorRule (RuleId "UseElemIndex") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: findIndex (== a) xs or findIndex (\x -> x == a)
    ExprApp fn args
      | isFindIndex imports fn ->
        case NEA.toArray args of
          [AppTerm predArg] ->
            case getEqArg imports (unwrapParens predArg) of
              Just a ->
                let aText = printArgument a
                in
                  [ LintWarning
                      { ruleId: RuleId "UseElemIndex"
                      , message: WarningMessage "findIndex (== a) can be simplified to elemIndex a"
                      , range: rangeOf expr
                      , severity: Warning
                      , suggestion: Just $ Suggestion
                          { replacement: ReplacementText ("elemIndex " <> aText)
                          , description: SuggestionDescription "Use elemIndex instead of findIndex (== a)"
                            , requiredImports: [ importing "Data.Array" "elemIndex" ]
                          }
                      }
                  ]
              Nothing -> []
          [AppTerm predArg, AppTerm xArg] ->
            case getEqArg imports (unwrapParens predArg) of
              Just a ->
                let
                  aText = printArgument a
                  x = printExpr xArg
                in
                  [ LintWarning
                      { ruleId: RuleId "UseElemIndex"
                      , message: WarningMessage "findIndex (== a) xs can be simplified to elemIndex a xs"
                      , range: rangeOf expr
                      , severity: Warning
                      , suggestion: Just $ Suggestion
                          { replacement: ReplacementText ("elemIndex " <> aText <> " " <> x)
                          , description: SuggestionDescription "Use elemIndex instead of findIndex (== a)"
                            , requiredImports: [ importing "Data.Array" "elemIndex" ]
                          }
                      }
                  ]
              Nothing -> []
          _ -> []
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  isFindIndex :: ImportInfo -> Expr Void -> Boolean
  isFindIndex imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "findIndex" && hasValue imports "findIndex"
  isFindIndex _ _ = false

  -- Check for (== a) section or (\x -> x == a) lambda
  getEqArg :: ImportInfo -> Expr Void -> Maybe (Expr Void)
  getEqArg imports e = case e of
    -- Section: (== a)
    ExprSection _ ->
      -- Sections are tricky to parse, skip for now
      Nothing
    -- Operator section in parens: (== a)
    ExprOp _lhs ops
      | hasOp imports "==" ->
        case NEA.toArray ops of
          [Tuple (QualifiedName { module: Nothing, name: Operator "==" }) _rhs] ->
            -- This would be `lhs == rhs`, not a section
            -- Sections appear differently
            Nothing
          _ -> Nothing
    -- Lambda: \x -> x == a
    ExprLambda { binders, body } ->
      case NEA.toArray binders of
        [binder] ->
          case getBinderName binder of
            Just varName ->
              case body of
                ExprOp lhs ops
                  | hasOp imports "==" ->
                    case NEA.toArray ops of
                      [Tuple (QualifiedName { module: Nothing, name: Operator "==" }) rhs] ->
                        -- Check if lhs is the bound variable
                        case lhs of
                          ExprIdent (QualifiedName { module: Nothing, name: Ident name })
                            | name == varName -> Just rhs
                          _ ->
                            -- Check if rhs is the bound variable
                            case rhs of
                              ExprIdent (QualifiedName { module: Nothing, name: Ident name })
                                | name == varName -> Just lhs
                              _ -> Nothing
                      _ -> Nothing
                _ -> Nothing
            Nothing -> Nothing
        _ -> Nothing
    _ -> Nothing

  getBinderName :: Binder Void -> Maybe String
  getBinderName (BinderVar (Name { name: Ident name })) = Just name
  getBinderName (BinderParens (Wrapped { value: inner })) = getBinderName inner
  getBinderName _ = Nothing

