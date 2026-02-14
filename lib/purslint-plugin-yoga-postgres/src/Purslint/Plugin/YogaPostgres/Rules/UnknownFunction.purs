module Purslint.Plugin.YogaPostgres.Rules.UnknownFunction where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Purslint.Plugin.YogaPostgres.DslMatcher (extractDslCalls, hasYogaPostgresImport)
import Purslint.Plugin.YogaPostgres.KnownFunctions (allKnownFunctions)
import Purslint.Plugin.YogaPostgres.SqlToken (SqlToken(..), tokenize)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module)

unknownFunctionRule :: Rule
unknownFunctionRule = mkRule (RuleId "YogaPostgres/UnknownFunction") run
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
      TFunction name
        | not (Set.member (String.toUpper name) allKnownFunctions) -> Just $ LintWarning
            { ruleId: RuleId "YogaPostgres/UnknownFunction"
            , message: WarningMessage $ "Unknown SQL function '" <> name <> "' in " <> call.functionName <> " clause"
            , range: rangeOf call.typeNode
            , severity: Warning
            , suggestion: Nothing
            }
      _ -> Nothing
