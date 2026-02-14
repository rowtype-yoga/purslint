module Purslint.Plugin.YogaPostgres.Rules.InvalidPredicateStructure where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.Tuple (Tuple(..))
import Purslint.Plugin.YogaPostgres.DslMatcher (SqlContext(..), extractDslCalls, hasYogaPostgresImport)
import Purslint.Plugin.YogaPostgres.SqlToken (SqlToken(..), tokenize)
import Purslint.Rule (Rule, RuleContext, mkRule)
import Purslint.Types (LintWarning(..), RuleId(..), Severity(..), WarningMessage(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Module)

invalidPredicateStructureRule :: Rule
invalidPredicateStructureRule = mkRule (RuleId "YogaPostgres/InvalidPredicateStructure") run
  where
  run :: RuleContext -> Module Void -> Array LintWarning
  run _ctx mod
    | not (hasYogaPostgresImport mod) = []
    | otherwise = do
        let calls = extractDslCalls mod
        calls # Array.concatMap checkCall

  checkCall call = case call.context of
    Predicate -> do
      let tokens = tokenize call.fragment
      checkTrailingConnective call tokens
        <> checkLeadingConnective call tokens
        <> checkDoubleConnectives call tokens
        <> checkAdjacentValues call tokens
    _ -> []

  checkTrailingConnective call tokens = case Array.last tokens of
    Just tok
      | isConnective tok -> [ mkWarning call "Trailing AND/OR at end of WHERE/HAVING clause" ]
    _ -> []

  checkLeadingConnective call tokens = case Array.head tokens of
    Just tok
      | isConnective tok -> [ mkWarning call "Leading AND/OR at start of WHERE/HAVING clause" ]
    _ -> []

  checkDoubleConnectives call tokens =
    Array.zip tokens (Array.drop 1 tokens) # Array.mapMaybe checkPair
    where
    checkPair (Tuple a b)
      | isKeyword a && isKeyword b && not (isLegitimateKeywordPair a b) =
          Just (mkWarning call "Invalid keyword sequence in WHERE/HAVING clause")
      | otherwise = Nothing

  checkAdjacentValues call tokens =
    Array.zip tokens (Array.drop 1 tokens) # Array.mapMaybe checkPair
    where
    checkPair (Tuple a b)
      | isValueLike a && isValueLike b =
          Just (mkWarning call "Adjacent values without operator in WHERE/HAVING clause")
      | otherwise = Nothing

  mkWarning call msg = LintWarning
    { ruleId: RuleId "YogaPostgres/InvalidPredicateStructure"
    , message: WarningMessage $ msg <> " in " <> call.functionName <> " clause"
    , range: rangeOf call.typeNode
    , severity: Error
    , suggestion: Nothing
    }

isConnective :: SqlToken -> Boolean
isConnective = case _ of
  TKeyword k -> upperKeyword k == "AND" || upperKeyword k == "OR"
  _ -> false

isKeyword :: SqlToken -> Boolean
isKeyword = case _ of
  TKeyword _ -> true
  _ -> false

isValueLike :: SqlToken -> Boolean
isValueLike = case _ of
  TParam _ -> true
  TIdent _ -> true
  TNumber _ -> true
  TStringLit _ -> true
  TStar -> true
  _ -> false

upperKeyword :: String -> String
upperKeyword = String.toUpper

isLegitimateKeywordPair :: SqlToken -> SqlToken -> Boolean
isLegitimateKeywordPair a b = case a, b of
  TKeyword k1, TKeyword k2 -> isLegitimate (upperKeyword k1) (upperKeyword k2)
  _, _ -> false

isLegitimate :: String -> String -> Boolean
isLegitimate u1 u2 =
  (u1 == "IS" && u2 == "NOT")
    || (u1 == "IS" && u2 == "NULL")
    || (u1 == "NOT" && u2 == "IN")
    || (u1 == "NOT" && u2 == "NULL")
    || (u1 == "NOT" && u2 == "BETWEEN")
    || (u1 == "NOT" && u2 == "LIKE")
    || (u1 == "NOT" && u2 == "ILIKE")
    || (u1 == "NOT" && u2 == "EXISTS")
    || (u1 == "NOT" && u2 == "SIMILAR")
