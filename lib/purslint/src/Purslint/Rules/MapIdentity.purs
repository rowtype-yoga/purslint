module Purslint.Rules.MapIdentity where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Purslint.Imports (ImportInfo, hasValue, hasOp)
import Purslint.Print (printExpr)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Operator(..), QualifiedName(..))

-- | Rule: map identity x -> x
-- | Also: identity <$> x -> x, x <#> identity -> x
mapIdentityRule :: Rule
mapIdentityRule = mkVisitorRule (RuleId "MapIdentity") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: map identity x
    ExprApp (ExprIdent qn) args
      | qn # isMap imports
      , [ AppTerm idExpr, AppTerm xExpr ] <- NEA.toArray args
      , idExpr # isIdentity imports ->
          [ LintWarning
              { ruleId: RuleId "MapIdentity"
              , message: WarningMessage "map identity is redundant"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText (printExpr xExpr)
                  , description: SuggestionDescription "map identity x can be simplified to x"
                    , requiredImports: []
                  }
              }
          ]
    -- Match: identity <$> x
    ExprOp lhs ops
      | isIdentity imports lhs
      , [ Tuple qn xExpr ] <- NEA.toArray ops
      , isMapOp imports qn ->
          [ LintWarning
              { ruleId: RuleId "MapIdentity"
              , message: WarningMessage "identity <$> is redundant"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText (printExpr xExpr)
                  , description: SuggestionDescription "identity <$> x can be simplified to x"
                    , requiredImports: []
                  }
              }
          ]
    -- Match: x <#> identity
    ExprOp lhs ops
      | [ Tuple qn idExpr ] <- NEA.toArray ops
      , isFlippedMapOp imports qn
      , isIdentity imports idExpr ->
          [ LintWarning
              { ruleId: RuleId "MapIdentity"
              , message: WarningMessage "<#> identity is redundant"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText (printExpr lhs)
                  , description: SuggestionDescription "x <#> identity can be simplified to x"
                    , requiredImports: []
                  }
              }
          ]
    _ -> []

  isMap :: ImportInfo -> QualifiedName Ident -> Boolean
  isMap imports (QualifiedName { module: Nothing, name: Ident name }) =
    name == "map" && hasValue imports "map"
  isMap _ _ = false

  isMapOp :: ImportInfo -> QualifiedName Operator -> Boolean
  isMapOp imports (QualifiedName { module: Nothing, name: Operator op }) =
    (op == "<$>" || op == "<$$>") && hasOp imports "<$>"
  isMapOp _ _ = false

  isFlippedMapOp :: ImportInfo -> QualifiedName Operator -> Boolean
  isFlippedMapOp imports (QualifiedName { module: Nothing, name: Operator op }) =
    (op == "<#>" || op == "<##>") && hasOp imports "<#>"
  isFlippedMapOp _ _ = false

  isIdentity :: ImportInfo -> Expr Void -> Boolean
  isIdentity imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    (name == "identity" && hasValue imports "identity") || (name == "id" && hasValue imports "id")
  isIdentity _ _ = false

