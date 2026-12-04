module Purslint.Rules.UseUnwrap where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Purslint.Layout (printArgument)
import Purslint.Rule (Rule, RuleContext, RuleVisitor, mkVisitorRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), Suggestion(..), SuggestionDescription(..), ReplacementText(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), QualifiedName(..))

-- | Rule: unwrap x -> un ?Constructor x
-- | Suggests replacing unwrap with typed hole to trigger type-directed search
useUnwrapRule :: Rule
useUnwrapRule = mkVisitorRule (RuleId "UseUnwrap") visitor
  where
  visitor :: RuleContext -> RuleVisitor
  visitor _ctx = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array LintWarning
  checkExpr expr = case expr of
    -- Match: unwrap x
    ExprApp fn args
      | isUnwrap fn
      , [AppTerm arg] <- NEA.toArray args
      -> let
           argText = printArgument arg
           replacement = "un ?Constructor " <> argText
         in
           [ LintWarning
               { ruleId: RuleId "UseUnwrap"
               , message: WarningMessage "unwrap can be replaced with un ?Constructor for type-directed search"
               , range: rangeOf expr
               , severity: Hint
               , suggestion: Just $ Suggestion
                   { replacement: ReplacementText replacement
                   , description: SuggestionDescription "Use un with typed hole to find the right accessor"
                     , requiredImports: []
                   }
               }
           ]
    -- Match: unwrap (partial application)
    ExprIdent qn
      | isUnwrapIdent qn
      -> [ LintWarning
             { ruleId: RuleId "UseUnwrap"
             , message: WarningMessage "unwrap can be replaced with un ?Constructor for type-directed search"
             , range: rangeOf expr
             , severity: Hint
             , suggestion: Just $ Suggestion
                 { replacement: ReplacementText "un ?Constructor"
                 , description: SuggestionDescription "Use un with typed hole to find the right accessor"
                   , requiredImports: []
                 }
             }
         ]
    _ -> []

  isUnwrap :: Expr Void -> Boolean
  isUnwrap (ExprIdent qn) = isUnwrapIdent qn
  isUnwrap _ = false

  isUnwrapIdent :: QualifiedName Ident -> Boolean
  isUnwrapIdent (QualifiedName { module: Nothing, name: Ident name }) = name == "unwrap"
  isUnwrapIdent _ = false

