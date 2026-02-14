module Purslint.Plugin.YogaPostgres.Rules.InvalidOrderByStructure where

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

invalidOrderByStructureRule :: Rule
invalidOrderByStructureRule = mkRule (RuleId "YogaPostgres/InvalidOrderByStructure") run
  where
  run :: RuleContext -> Module Void -> Array LintWarning
  run _ctx mod
    | not (hasYogaPostgresImport mod) = []
    | otherwise = do
        let calls = extractDslCalls mod
        calls # Array.concatMap checkCall

  checkCall call = case call.context of
    OrderByList -> do
      let tokens = tokenize call.fragment
      checkEmpty call tokens
        <> checkLeadingComma call tokens
        <> checkTrailingComma call tokens
        <> checkDoubleComma call tokens
        <> checkNoColumns call tokens
    _ -> []

  checkEmpty call tokens
    | Array.null tokens = [ mkWarning call "Empty ORDER BY clause" ]
    | otherwise = []

  checkLeadingComma call tokens = case Array.head tokens of
    Just TComma -> [ mkWarning call "Leading comma in ORDER BY clause" ]
    _ -> []

  checkTrailingComma call tokens = case Array.last tokens of
    Just TComma -> [ mkWarning call "Trailing comma in ORDER BY clause" ]
    _ -> []

  checkDoubleComma call tokens =
    Array.zip tokens (Array.drop 1 tokens) # Array.mapMaybe checkPair
    where
    checkPair (Tuple TComma TComma) = Just (mkWarning call "Double comma in ORDER BY clause")
    checkPair _ = Nothing

  checkNoColumns call tokens
    | Array.length tokens > 0 && not (Array.any isColumnLike tokens) =
        [ mkWarning call "ORDER BY clause has no column references" ]
    | otherwise = []

  mkWarning call msg = LintWarning
    { ruleId: RuleId "YogaPostgres/InvalidOrderByStructure"
    , message: WarningMessage $ msg <> ": '" <> call.fragment <> "'"
    , range: rangeOf call.typeNode
    , severity: Error
    , suggestion: Nothing
    }

isColumnLike :: SqlToken -> Boolean
isColumnLike = case _ of
  TIdent _ -> true
  _ -> false

isModifierKeyword :: String -> Boolean
isModifierKeyword s = do
  let u = String.toUpper s
  u == "ASC" || u == "DESC" || u == "NULLS" || u == "FIRST" || u == "LAST"
