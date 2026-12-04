module Purslint.Rules.ConcatMap where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..), importingAlongside)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..), Wrapped(..))

-- | Rule: concat (map f x) -> concatMap f x
-- | Also: join (map f x) -> (=<<) f x (for Monads)
concatMapRule :: Rule
concatMapRule = mkVisitorRule (RuleId "ConcatMap") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: concat (map f x) or join (map f x)
    ExprApp (ExprIdent qn) args
      | qn # isConcatOrJoin imports
      , AppTerm innerExpr <- NEA.head args ->
          checkInnerMap imports expr qn (unwrapParens innerExpr)
    _ -> []

  unwrapParens :: Expr Void -> Expr Void
  unwrapParens (ExprParens (Wrapped { value })) = unwrapParens value
  unwrapParens e = e

  checkInnerMap :: ImportInfo -> Expr Void -> QualifiedName Ident -> Expr Void -> Array LintWarning
  checkInnerMap imports fullExpr fnQn innerExpr =
    case innerExpr of
      ExprApp mapFn innerArgs
        | isMapApp imports mapFn
        , [ AppTerm fExpr, AppTerm xExpr ] <- NEA.toArray innerArgs ->
            let
              fnName = getIdentName fnQn
              replacementFn = if fnName == "concat" then "concatMap" else "(=<<)"
              f = printExpr fExpr
              x = printExpr xExpr
              replacement = replacementFn <> " " <> f <> " " <> x
              msg = fnName <> " (map f x) can be replaced with " <> replacementFn <> " f x"
            in
              [ LintWarning
                  { ruleId: RuleId "ConcatMap"
                  , message: WarningMessage $ "Use " <> replacementFn <> " instead of " <> fnName <> " composed with map"
                  , range: rangeOf fullExpr
                  , severity: Hint
                  , suggestion: Just $ Suggestion
                      { replacement: ReplacementText replacement
                      , description: SuggestionDescription msg
                        , requiredImports: if fnName == "concat" then [ importingAlongside imports.origins "concat" "Data.Array" "concatMap" ] else []
                      }
                  }
              ]
      _ -> []

  isMapApp :: ImportInfo -> Expr Void -> Boolean
  isMapApp imports (ExprIdent qn) = isMap imports qn
  isMapApp _ _ = false

  isMap :: ImportInfo -> QualifiedName Ident -> Boolean
  isMap imports (QualifiedName { module: Nothing, name: Ident name }) =
    name == "map" && hasValue imports "map"
  isMap _ _ = false

  isConcatOrJoin :: ImportInfo -> QualifiedName Ident -> Boolean
  isConcatOrJoin imports (QualifiedName { module: Nothing, name: Ident name }) =
    (name == "concat" && hasValue imports "concat") || (name == "join" && hasValue imports "join")
  isConcatOrJoin _ _ = false

  getIdentName :: QualifiedName Ident -> String
  getIdentName (QualifiedName { module: Nothing, name: Ident name }) = name
  getIdentName _ = ""

