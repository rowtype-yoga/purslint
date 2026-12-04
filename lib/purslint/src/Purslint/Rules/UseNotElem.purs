module Purslint.Rules.UseNotElem where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importing)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: not (elem x y) -> notElem x y
useNotElemRule :: Rule
useNotElemRule = mkVisitorRule (RuleId "UseNotElem") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: not (elem x y)
    ExprApp fnExpr args | isNot imports fnExpr ->
      case NEA.toArray args of
        [AppTerm innerExpr] ->
          case getElemArgs imports innerExpr of
            Just { x, y } ->
              let xText = printArgument x
                  yText = printExpr y
              in
                [ LintWarning
                    { ruleId: RuleId "UseNotElem"
                    , message: WarningMessage "not (elem x y) can be simplified to notElem x y"
                    , range: rangeOf expr
                    , severity: Warning
                    , suggestion: Just $ Suggestion
                        { replacement: ReplacementText ("notElem " <> xText <> " " <> yText)
                        , description: SuggestionDescription "Use notElem instead of not (elem ...)"
                          , requiredImports: [ importing "Data.Foldable" "notElem" ]
                        }
                    }
                ]
            Nothing -> []
        _ -> []
    _ -> []

  isNot :: ImportInfo -> Expr Void -> Boolean
  isNot imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "not" && hasValue imports "not"
  isNot _ _ = false

  getElemArgs :: ImportInfo -> Expr Void -> Maybe { x :: Expr Void, y :: Expr Void }
  getElemArgs imports (ExprApp fnExpr args) =
    case fnExpr of
      ExprIdent (QualifiedName { module: Nothing, name: Ident name }) | name == "elem" && hasValue imports "elem" ->
        case NEA.toArray args of
          [AppTerm x, AppTerm y] -> Just { x, y }
          _ -> Nothing
      _ -> Nothing
  getElemArgs imports (ExprParens (Wrapped { value })) = getElemArgs imports value
  getElemArgs _ _ = Nothing

