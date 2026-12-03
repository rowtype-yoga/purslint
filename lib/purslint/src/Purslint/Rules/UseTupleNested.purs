module Purslint.Rules.UseTupleNested where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Void (Void)
import Purslint.Print (printBinder, printExpr, printType)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (foldMapModule)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Module, Proper(..), QualifiedName(..), Type(..))

-- | Rule: Rewrite Tuple a b to a /\ b at both type and value level
-- |
-- | Value level: Tuple x y -> x /\ y
-- | Type level: Tuple A B -> A /\ B
-- | Pattern level: Tuple x y -> x /\ y
useTupleNestedRule :: Rule
useTupleNestedRule = mkVisitorRule (RuleId "UseTupleNested") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx =
    { onExpr: checkExpr
    , onBinder: checkBinder
    , onType: checkType
    , onDecl: mempty
    }

  -- Check expressions for Tuple constructor
  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    -- Match: Tuple a b
    ExprApp fn args ->
      case fn of
        ExprConstructor (QualifiedName { name: Proper "Tuple" }) ->
          case NEA.toArray args of
            -- Binary Tuple application: Tuple a b
            [AppTerm arg1, AppTerm arg2] ->
              let
                arg1Str = printExpr arg1
                arg2Str = printExpr arg2
                replacement = arg1Str <> " /\\ " <> arg2Str
              in
                [ LintWarning
                    { ruleId: RuleId "UseTupleNested"
                    , message: WarningMessage "Use nested tuple operator (/\\) instead of Tuple constructor"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText replacement
                        , description: SuggestionDescription "Replace Tuple a b with a /\\ b"
                        , requiredImports:
                            [ { moduleName: "Data.Tuple.Nested"
                              , importItem: Just "(/\\)"
                              , codeText: Just "(/\\)"
                              , qualifier: Nothing
                              }
                            ]
                        }
                    }
                ]
            _ -> []
        _ -> []
    _ -> []

  -- Check binders for Tuple pattern
  checkBinder :: Binder Void -> Array LintWarning
  checkBinder binder = case binder of
    -- Match: Tuple x y in patterns
    BinderConstructor (QualifiedName { name: Proper "Tuple" }) args ->
      case args of
        [arg1, arg2] ->
          let
            arg1Str = printBinder arg1
            arg2Str = printBinder arg2
            replacement = arg1Str <> " /\\ " <> arg2Str
          in
            [ LintWarning
                { ruleId: RuleId "UseTupleNested"
                , message: WarningMessage "Use nested tuple operator (/\\) instead of Tuple constructor"
                , range: rangeOf binder
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText replacement
                    , description: SuggestionDescription "Replace Tuple x y with x /\\ y"
                    , requiredImports:
                        [ { moduleName: "Data.Tuple.Nested"
                          , importItem: Just "(/\\)"
                          , codeText: Just "(/\\)"
                          , qualifier: Nothing
                          }
                        ]
                    }
                }
            ]
        _ -> []
    _ -> []

  -- Check types for Tuple type constructor
  checkType :: Type Void -> Array LintWarning
  checkType typ = case typ of
    -- Match: Tuple A B
    TypeApp (TypeConstructor (QualifiedName { name: Proper "Tuple" })) args ->
      case NEA.toArray args of
        [arg1, arg2] ->
          let
            arg1Str = printType arg1
            arg2Str = printType arg2
            replacement = arg1Str <> " /\\ " <> arg2Str
          in
            [ LintWarning
                { ruleId: RuleId "UseTupleNested"
                , message: WarningMessage "Use nested tuple operator (/\\) instead of Tuple type constructor"
                , range: rangeOf typ
                , severity: Warning
                , suggestion: Just $ Suggestion
                    { replacement: ReplacementText replacement
                    , description: SuggestionDescription "Replace Tuple A B with A /\\ B"
                    , requiredImports:
                        [ { moduleName: "Data.Tuple.Nested"
                          , importItem: Just "type (/\\)"
                          , codeText: Just "type (/\\)"
                          , qualifier: Nothing
                          }
                        ]
                    }
                }
            ]
        _ -> []
    _ -> []
