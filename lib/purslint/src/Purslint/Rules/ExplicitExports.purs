module Purslint.Rules.ExplicitExports where

import Prelude

import Data.Maybe (Maybe(..))
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module(..), ModuleHeader(..), ModuleName(..), Name(..))

-- | Elements of PureScript Style #98: an export list says what a module offers and lets
-- | the compiler find what nobody uses. `Main` is exempt.
explicitExportsRule :: Rule
explicitExportsRule = mkRule (RuleId "ExplicitExports") check
  where
  check :: RuleContext -> Module Void -> Array LintWarning
  check _ctx (Module { header: ModuleHeader header }) = case header.exports, header.name of
    Nothing, name@(Name { name: ModuleName moduleName }) | moduleName /= "Main" ->
      [ notice "ExplicitExports" Hint "Give the module an export list" (rangeOf name) ]
    _, _ -> []
