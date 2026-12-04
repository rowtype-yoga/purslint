module Purslint.Rules.UseSequence where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..))

-- | Rule: traverse identity -> sequence
-- | Also: for x identity -> sequence x
useSequenceRule :: Rule
useSequenceRule = mkVisitorRule (RuleId "UseSequence") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor ctx = defaultMonoidalVisitor { onExpr = checkExpr ctx.imports }

  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: traverse identity
    ExprApp fnExpr args | isTraverse imports fnExpr ->
      case NEA.toArray args of
        [AppTerm idExpr] | isIdentity imports idExpr ->
          [ LintWarning
              { ruleId: RuleId "UseSequence"
              , message: WarningMessage "traverse identity can be simplified to sequence"
              , range: rangeOf expr
              , severity: Warning
              , suggestion: Just $ Suggestion
                  { replacement: ReplacementText "sequence"
                  , description: SuggestionDescription "Use sequence instead of traverse identity"
                  , requiredImports:
                      [ { moduleName: "Data.Traversable"
                        , importItem: Just "sequence"
                        , codeText: Just "sequence"
                        , qualifier: Nothing
                        }
                      ]
                  }
              }
          ]
        _ -> []
    _ -> []

  isTraverse :: ImportInfo -> Expr Void -> Boolean
  isTraverse imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "traverse" && hasValue imports "traverse"
  isTraverse _ _ = false

  isIdentity :: ImportInfo -> Expr Void -> Boolean
  isIdentity imports (ExprIdent (QualifiedName { module: Nothing, name: Ident name })) =
    name == "identity" && hasValue imports "identity"
  isIdentity _ _ = false

