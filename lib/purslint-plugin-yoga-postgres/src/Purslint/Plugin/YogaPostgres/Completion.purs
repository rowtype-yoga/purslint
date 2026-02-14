module Purslint.Plugin.YogaPostgres.Completion
  ( sqlCompletionProvider
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Purslint.LSP.Types (CompletionItem, CompletionItemKind(..), CompletionProvider)
import Purslint.Plugin.YogaPostgres.KnownFunctions (knownAggregateFunctions, knownWindowFunctions, knownScalarFunctions)

sqlCompletionProvider :: CompletionProvider
sqlCompletionProvider =
  { triggerCharacters: [ " ", "\"" ]
  , provide: \content line char -> pure (provideCompletions content line char)
  }

provideCompletions :: String -> Int -> Int -> Array CompletionItem
provideCompletions content line char = case detectSqlContext content line char of
  Nothing -> []
  Just { context, prefix } -> do
    let items = completionsForContext context
    filterByPrefix prefix items

data SqlContext
  = SelectList
  | Predicate
  | OrderByList
  | GroupByList
  | ColumnList
  | LimitOffset

filterByPrefix :: String -> Array CompletionItem -> Array CompletionItem
filterByPrefix prefix items
  | String.null prefix = items
  | otherwise = do
      let upper = String.toUpper prefix
      Array.filter (\item -> String.toUpper item.label # startsWith upper) items

startsWith :: String -> String -> Boolean
startsWith pfx str = String.take (String.length pfx) str == pfx

type ContextInfo =
  { context :: SqlContext
  , prefix :: String
  }

detectSqlContext :: String -> Int -> Int -> Maybe ContextInfo
detectSqlContext content line char = do
  let lines = String.split (Pattern "\n") content
  currentLine <- Array.index lines line
  let beforeCursor = String.take char currentLine
  { stringContent, beforeAt } <- findTypeString beforeCursor
  let fnName = findDslFunction beforeAt lines line
  ctx <- functionToContext fnName
  let prefix = extractPrefix stringContent
  Just { context: ctx, prefix }

findTypeString :: String -> Maybe { stringContent :: String, beforeAt :: String }
findTypeString beforeCursor = do
  let chars = SCU.toCharArray beforeCursor
  let len = Array.length chars
  findAtQuote chars (len - 1)
  where
  findAtQuote chars idx
    | idx < 1 = Nothing
    | otherwise = case Array.index chars idx of
        Just '"' ->
          if idx >= 1 then case Array.index chars (idx - 1) of
            Just '@' -> do
              let stringContent = SCU.fromCharArray (Array.drop (idx + 1) chars)
              let beforeAt = SCU.fromCharArray (Array.take (idx - 1) chars)
              Just { stringContent, beforeAt }
            _ -> checkForClosingQuote chars idx
          else Nothing
        _ -> findAtQuote chars (idx - 1)

  checkForClosingQuote chars quoteIdx = do
    let before = Array.take quoteIdx chars
    let afterLastAtQuote = findLastAtQuote before (Array.length before - 1)
    case afterLastAtQuote of
      Nothing -> Nothing
      Just atIdx -> do
        let stringContent = SCU.fromCharArray (Array.slice (atIdx + 2) (Array.length chars) chars)
        let beforeAt = SCU.fromCharArray (Array.take atIdx chars)
        Just { stringContent, beforeAt }

  findLastAtQuote chars idx
    | idx < 1 = Nothing
    | otherwise = case Array.index chars idx of
        Just '"' -> case Array.index chars (idx - 1) of
          Just '@' -> Just (idx - 1)
          _ -> findLastAtQuote chars (idx - 1)
        _ -> findLastAtQuote chars (idx - 1)

findDslFunction :: String -> Array String -> Int -> Maybe String
findDslFunction beforeAt lines currentLine = do
  let trimmed = String.trim beforeAt
  case extractTrailingIdent trimmed of
    Just name | isDslFunction name -> Just name
    _ -> do
      let withHash = trimEnd beforeAt
      if takeRight 1 withHash == "#" then do
        let beforeHash = String.trim (dropRight 1 withHash)
        case extractTrailingIdent beforeHash of
          Just name | isDslFunction name -> Just name
          _ -> scanPreviousLines lines currentLine
      else scanPreviousLines lines currentLine

scanPreviousLines :: Array String -> Int -> Maybe String
scanPreviousLines lines currentLine = go (currentLine - 1) 5
  where
  go _ 0 = Nothing
  go idx remaining
    | idx < 0 = Nothing
    | otherwise = case Array.index lines idx of
        Nothing -> Nothing
        Just ln -> do
          let trimmed = String.trim ln
          case extractFunctionFromLine trimmed of
            Just name -> Just name
            Nothing -> go (idx - 1) (remaining - 1)

extractFunctionFromLine :: String -> Maybe String
extractFunctionFromLine ln = do
  let stripped = stripTrailingAtString ln
  let trimmed = String.trim stripped
  if takeRight 1 trimmed == "#" then do
    let beforeHash = String.trim (dropRight 1 trimmed)
    case extractTrailingIdent beforeHash of
      Just name | isDslFunction name -> Just name
      _ -> Nothing
  else case extractTrailingIdent trimmed of
    Just name | isDslFunction name -> Just name
    _ -> Nothing

stripTrailingAtString :: String -> String
stripTrailingAtString s = case String.lastIndexOf (Pattern "@\"") s of
  Nothing -> s
  Just idx -> String.take idx s

extractTrailingIdent :: String -> Maybe String
extractTrailingIdent str = do
  let chars = SCU.toCharArray str
  let reversed = Array.reverse chars
  let wordChars = Array.takeWhile isWordChar reversed
  if Array.null wordChars then Nothing
  else Just (SCU.fromCharArray (Array.reverse wordChars))

isWordChar :: Char -> Boolean
isWordChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' || (c >= '0' && c <= '9')

isDslFunction :: String -> Boolean
isDslFunction = case _ of
  "select" -> true
  "selectDistinct" -> true
  "selectDistinctOn" -> true
  "returning" -> true
  "where_" -> true
  "having" -> true
  "innerJoin" -> true
  "leftJoin" -> true
  "innerJoinAs" -> true
  "leftJoinAs" -> true
  "orderBy" -> true
  "groupBy" -> true
  "limit" -> true
  "offset" -> true
  "onConflictDoNothing" -> true
  "onConflict" -> true
  _ -> false

functionToContext :: Maybe String -> Maybe SqlContext
functionToContext = case _ of
  Just "select" -> Just SelectList
  Just "selectDistinct" -> Just SelectList
  Just "selectDistinctOn" -> Just SelectList
  Just "returning" -> Just SelectList
  Just "where_" -> Just Predicate
  Just "having" -> Just Predicate
  Just "innerJoin" -> Just Predicate
  Just "leftJoin" -> Just Predicate
  Just "innerJoinAs" -> Just Predicate
  Just "leftJoinAs" -> Just Predicate
  Just "orderBy" -> Just OrderByList
  Just "groupBy" -> Just GroupByList
  Just "limit" -> Just LimitOffset
  Just "offset" -> Just LimitOffset
  Just "onConflictDoNothing" -> Just ColumnList
  Just "onConflict" -> Just ColumnList
  _ -> Nothing

extractPrefix :: String -> String
extractPrefix str = do
  let chars = SCU.toCharArray str
  let reversed = Array.reverse chars
  let prefixChars = Array.takeWhile isPrefixChar reversed
  SCU.fromCharArray (Array.reverse prefixChars)

isPrefixChar :: Char -> Boolean
isPrefixChar c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' || (c >= '0' && c <= '9')


trimEnd :: String -> String
trimEnd s = do
  let chars = SCU.toCharArray s
  let trimmed = Array.reverse (Array.dropWhile (\c -> c == ' ' || c == '	' || c == '
' || c == '') (Array.reverse chars))
  SCU.fromCharArray trimmed

takeRight :: Int -> String -> String
takeRight n s = SCU.drop (SCU.length s - n) s

dropRight :: Int -> String -> String
dropRight n s = SCU.take (SCU.length s - n) s

completionsForContext :: SqlContext -> Array CompletionItem
completionsForContext = case _ of
  SelectList -> selectCompletions
  Predicate -> predicateCompletions
  OrderByList -> orderByCompletions
  GroupByList -> []
  ColumnList -> []
  LimitOffset -> limitCompletions

selectCompletions :: Array CompletionItem
selectCompletions =
  functionCompletions <> selectKeywordCompletions

predicateCompletions :: Array CompletionItem
predicateCompletions =
  predicateKeywordCompletions <> functionCompletions

orderByCompletions :: Array CompletionItem
orderByCompletions =
  [ mkKeyword "ASC" "Sort ascending"
  , mkKeyword "DESC" "Sort descending"
  , mkKeyword "NULLS" "Null ordering"
  , mkKeyword "FIRST" "Nulls first"
  , mkKeyword "LAST" "Nulls last"
  ]

limitCompletions :: Array CompletionItem
limitCompletions =
  [ { label: "$"
    , kind: CompletionVariable
    , detail: Just "Parameter reference"
    , documentation: Just "Use $paramName to pass a value"
    , insertText: Just "$"
    }
  ]

functionCompletions :: Array CompletionItem
functionCompletions =
  aggregateFnCompletions <> windowFnCompletions <> scalarFnCompletions

aggregateFnCompletions :: Array CompletionItem
aggregateFnCompletions = Set.toUnfoldable knownAggregateFunctions # map \name ->
  mkFunction name "Aggregate function"

windowFnCompletions :: Array CompletionItem
windowFnCompletions = Set.toUnfoldable knownWindowFunctions # map \name ->
  mkFunction name "Window function"

scalarFnCompletions :: Array CompletionItem
scalarFnCompletions = Set.toUnfoldable knownScalarFunctions # map \name ->
  mkFunction name "Scalar function"

selectKeywordCompletions :: Array CompletionItem
selectKeywordCompletions =
  [ mkKeyword "AS" "Column alias"
  , mkKeyword "DISTINCT" "Distinct values"
  , mkKeyword "OVER" "Window specification"
  , mkKeyword "PARTITION" "Partition by"
  , mkKeyword "BY" "Group/partition by"
  , mkKeyword "ORDER" "Order by"
  , mkKeyword "CASE" "Case expression"
  , mkKeyword "WHEN" "When clause"
  , mkKeyword "THEN" "Then clause"
  , mkKeyword "ELSE" "Else clause"
  , mkKeyword "END" "End case"
  , mkKeyword "ASC" "Sort ascending"
  , mkKeyword "DESC" "Sort descending"
  ]

predicateKeywordCompletions :: Array CompletionItem
predicateKeywordCompletions =
  [ mkKeyword "AND" "Logical AND"
  , mkKeyword "OR" "Logical OR"
  , mkKeyword "NOT" "Logical NOT"
  , mkKeyword "IS" "IS comparison"
  , mkKeyword "NULL" "NULL value"
  , mkKeyword "IN" "IN set"
  , mkKeyword "ANY" "ANY array"
  , mkKeyword "ALL" "ALL array"
  , mkKeyword "EXISTS" "EXISTS subquery"
  , mkKeyword "BETWEEN" "Range check"
  , mkKeyword "LIKE" "Pattern match"
  , mkKeyword "ILIKE" "Case-insensitive pattern match"
  , mkKeyword "TRUE" "Boolean true"
  , mkKeyword "FALSE" "Boolean false"
  , mkKeyword "CASE" "Case expression"
  , mkKeyword "WHEN" "When clause"
  , mkKeyword "THEN" "Then clause"
  , mkKeyword "ELSE" "Else clause"
  , mkKeyword "END" "End case"
  ]

mkFunction :: String -> String -> CompletionItem
mkFunction name detail =
  { label: name
  , kind: CompletionFunction
  , detail: Just detail
  , documentation: Nothing
  , insertText: Just (name <> "()")
  }

mkKeyword :: String -> String -> CompletionItem
mkKeyword name detail =
  { label: name
  , kind: CompletionKeyword
  , detail: Just detail
  , documentation: Nothing
  , insertText: Nothing
  }
