module Purslint.Plugin.YogaPostgres.Rules.UnbalancedParens where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Purslint.Plugin.YogaPostgres.DslMatcher (extractDslCalls, hasYogaPostgresImport)
import Purslint.Plugin.YogaPostgres.SqlToken (SqlToken(..), tokenize)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module)

unbalancedParensRule :: Rule
unbalancedParensRule = mkRule (RuleId "YogaPostgres/UnbalancedParens") run
  where
  run :: RuleContext -> Module Void -> Array LintWarning
  run _ctx mod
    | not (hasYogaPostgresImport mod) = []
    | otherwise = do
        let calls = extractDslCalls mod
        calls # Array.concatMap checkCall

  checkCall call = do
    let tokens = tokenize call.fragment
    let emptyWarning
          | Array.null tokens =
              [ LintWarning
                  { ruleId: RuleId "YogaPostgres/UnbalancedParens"
                  , message: WarningMessage $ "Empty SQL fragment in " <> call.functionName <> " clause"
                  , range: rangeOf call.typeNode
                  , severity: Warning
                  , suggestion: Nothing
                  }
              ]
          | otherwise = []
    let parenResult = foldl countParens { depth: 0, valid: true } tokens
    let parenWarning
          | not parenResult.valid || parenResult.depth /= 0 =
              [ LintWarning
                  { ruleId: RuleId "YogaPostgres/UnbalancedParens"
                  , message: WarningMessage $ "Unbalanced parentheses in " <> call.functionName <> " clause"
                  , range: rangeOf call.typeNode
                  , severity: Error
                  , suggestion: Nothing
                  }
              ]
          | otherwise = []
    emptyWarning <> parenWarning

  countParens :: { depth :: Int, valid :: Boolean } -> SqlToken -> { depth :: Int, valid :: Boolean }
  countParens acc _
    | not acc.valid = acc
  countParens acc TLParen = acc { depth = acc.depth + 1 }
  countParens acc TRParen
    | acc.depth <= 0 = { depth: acc.depth - 1, valid: false }
    | otherwise = acc { depth = acc.depth - 1 }
  countParens acc _ = acc
