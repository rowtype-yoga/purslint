module Purslint.Rules.TopLevelComponentOnly where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Void (Void)
import Purslint.Imports (ImportInfo, hasValue)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapModule)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), Module, QualifiedName(..))

-- | Rule: Yoga.React.component must only be used at the top-level
-- | This prevents bugs where components are recreated on every render
topLevelComponentOnlyRule :: Rule
topLevelComponentOnlyRule = mkRule (RuleId "TopLevelComponentOnly") run
  where
  run :: RuleContext -> Module Void -> Array LintWarning
  run ctx = foldMapModule visitor
    where
    imports = ctx.imports
    visitor = defaultMonoidalVisitor { onExpr = checkExpr imports }

  -- The key insight: if we see component in ANY expression context,
  -- it means it's being used in a nested position (not top-level module binding)
  checkExpr :: ImportInfo -> Expr Void -> Array LintWarning
  checkExpr imports expr = case expr of
    -- Match: component "name" fn (application)
    ExprApp fn _args
      | isYogaReactComponent imports fn ->
        [ LintWarning
            { ruleId: RuleId "TopLevelComponentOnly"
            , message: WarningMessage "Yoga.React.component must only be used at the top-level. Using it inside a function or component will recreate the component on every call, breaking React's identity and losing state."
            , range: rangeOf expr
            , severity: Error
            , suggestion: Nothing
            }
        ]
    _ -> []

  isYogaReactComponent :: ImportInfo -> Expr Void -> Boolean
  isYogaReactComponent imports (ExprIdent (QualifiedName { name: Ident name })) =
    name == "component" && hasValue imports "component"
  isYogaReactComponent _ _ = false
