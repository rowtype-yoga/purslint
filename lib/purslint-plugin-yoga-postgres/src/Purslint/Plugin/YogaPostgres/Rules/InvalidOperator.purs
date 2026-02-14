module Purslint.Plugin.YogaPostgres.Rules.InvalidOperator where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Purslint.Plugin.YogaPostgres.DslMatcher (extractDslCalls, hasYogaPostgresImport)
import Purslint.Plugin.YogaPostgres.SqlToken (SqlToken(..), tokenize)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module)

invalidOperatorRule :: Rule
invalidOperatorRule = mkRule (RuleId "YogaPostgres/InvalidOperator") run
  where
  run :: RuleContext -> Module Void -> Array LintWarning
  run _ctx mod
    | not (hasYogaPostgresImport mod) = []
    | otherwise = do
        let calls = extractDslCalls mod
        calls # Array.concatMap checkCall

  checkCall call = do
    let tokens = tokenize call.fragment
    tokens # Array.mapMaybe \tok -> case tok of
      TUnknown op -> Just $ LintWarning
        { ruleId: RuleId "YogaPostgres/InvalidOperator"
        , message: WarningMessage $ "Unknown SQL operator '" <> op <> "' in " <> call.functionName <> " clause"
        , range: rangeOf call.typeNode
        , severity: Warning
        , suggestion: Nothing
        }
      _ -> Nothing
