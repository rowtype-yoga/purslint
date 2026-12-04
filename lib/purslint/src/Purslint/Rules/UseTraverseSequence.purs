module Purslint.Rules.UseTraverseSequence where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: sequence (map f x) -> traverse f x
useTraverseSequenceRule :: Rule
useTraverseSequenceRule = mkVisitorRule (RuleId "UseTraverseSequence") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: sequence (map f x)
    ExprApp fnExpr args | isSequence imports fnExpr ->
      case NEA.toArray args of
        [AppTerm mapExpr] ->
          case getMapArgs imports mapExpr of
            Just { f, x } ->
              let fText = printArgument f
                  xText = printExpr x
              in
                [ LintWarning
                    { ruleId: RuleId "UseTraverseSequence"
                    , message: WarningMessage "sequence (map f x) can be simplified to traverse f x"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText ("traverse " <> fText <> " " <> xText)
                        , description: SuggestionDescription "Use traverse instead of sequence (map ...)"
                        , requiredImports:
                            [ { moduleName: "Data.Traversable"
                              , importItem: Just "traverse"
                              , codeText: Just "traverse"
                              , qualifier: Nothing
                              }
                            ]
                        }
                    }
                ]
            Nothing -> []
        _ -> []
    _ -> []

  isSequence :: ImportInfo -> Expr Void -> Boolean
  isSequence imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    (name == "sequence" || name == "sequenceA") && hasValue imports name
  isSequence _ _ = false

  getMapArgs :: ImportInfo -> Expr Void -> Maybe { f :: Expr Void, x :: Expr Void }
  getMapArgs imports (ExprApp fnExpr args) =
    case fnExpr of
      ExprIdent (QualifiedName { module: Nothing, name: Ident name }) | name == "map" && hasValue imports "map" ->
        case NEA.toArray args of
          [AppTerm f, AppTerm x] -> Just { f, x }
          _ -> Nothing
      _ -> Nothing
  getMapArgs imports (ExprParens (Wrapped { value })) = getMapArgs imports value
  getMapArgs _ _ = Nothing

