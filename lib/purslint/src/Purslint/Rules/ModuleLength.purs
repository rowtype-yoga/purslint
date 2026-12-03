module Purslint.Rules.ModuleLength where

import Prelude

import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning, RuleId(..), Severity(..), notice)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module(..), ModuleHeader(..))

-- | Elements of PureScript Style #103: past about 400 lines a module usually holds more
-- | than one idea; split it.
moduleLengthRule :: Rule
moduleLengthRule = mkRule (RuleId "ModuleLength") check
  where
  check :: RuleContext -> Module Void -> Array LintWarning
  check _ctx mod@(Module { header: ModuleHeader header }) =
    if lines > limit then [ notice "ModuleLength" Hint ("The module has " <> show lines <> " lines: consider splitting it (about " <> show limit <> " is plenty)") (rangeOf header.name) ]
    else []
    where
    lines = (rangeOf mod).end.line + 1

  limit = 400
