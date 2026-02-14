module Purslint.Plugin.YogaPostgres.Rules.InvalidLimitOffset where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Purslint.Plugin.YogaPostgres.DslMatcher (SqlContext(..), extractDslCalls, hasYogaPostgresImport)
import Purslint.Plugin.YogaPostgres.SqlToken (SqlToken(..), tokenize)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module)

invalidLimitOffsetRule :: Rule
invalidLimitOffsetRule = mkRule (RuleId "YogaPostgres/InvalidLimitOffset") run
  where
  run :: RuleContext -> Module Void -> Array LintWarning
  run _ctx mod
    | not (hasYogaPostgresImport mod) = []
    | otherwise = do
        let calls = extractDslCalls mod
        calls # Array.concatMap checkCall

  checkCall call = case call.context of
    LimitOffset -> do
      let tokens = tokenize call.fragment
      case tokens of
        [ TNumber n ]
          | isPositiveInteger n -> []
        [ TParam _ ] -> []
        _ ->
          [ LintWarning
              { ruleId: RuleId "YogaPostgres/InvalidLimitOffset"
              , message: WarningMessage $ "LIMIT/OFFSET must be a positive integer or $parameter, got '" <> call.fragment <> "'"
              , range: rangeOf call.typeNode
              , severity: Error
              , suggestion: Nothing
              }
          ]
    _ -> []

  isPositiveInteger :: String -> Boolean
  isPositiveInteger s = do
    let chars = SCU.toCharArray s
    Array.length chars > 0 && Array.all isDigitChar chars

  isDigitChar :: Char -> Boolean
  isDigitChar c = c >= '0' && c <= '9'
