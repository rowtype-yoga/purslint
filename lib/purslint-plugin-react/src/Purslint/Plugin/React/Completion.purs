module Purslint.Plugin.React.Completion
  ( propsCompletionProvider
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff, delay, try)
import Effect.Class (liftEffect)
import Foreign (Foreign)
import Purslint.LSP.Types (CompletionItem, CompletionItemKind(..), CompletionProvider)
import Purslint.Plugin.React.Components as Components
import Purslint.Plugin.React.CursorContext as CursorContext
import Purslint.Plugin.React.IDE as IDE
import Purslint.Plugin.React.PropIndex as PropIndex
import Purslint.Plugin.React.SQLite as SQLite
import Unsafe.Coerce (unsafeCoerce)

propsCompletionProvider :: SQLite.Database -> Effect (Maybe Int) -> CompletionProvider
propsCompletionProvider db getPort =
  { triggerCharacters: [ "{", "," ]
  , provide: \content line char -> do
      let ctx = CursorContext.analyzeContext content line char
      case ctx.position of
        CursorContext.FieldName ->
          case extractIdentifierBeforeCursor content line char of
            Nothing -> pure []
            Just identifier -> do
              -- Yield to event loop before doing synchronous SQLite work
              delay (Milliseconds 0.0)
              fields <- liftEffect $ PropIndex.lookupProps db identifier
              case fields of
                [] -> onDemandRecordCompletion getPort identifier
                _ -> pure $ map fieldToCompletion fields
        _ -> pure []
  }

onDemandRecordCompletion :: Effect (Maybe Int) -> String -> Aff (Array CompletionItem)
onDemandRecordCompletion getPort identifier = do
  mPort <- liftEffect getPort
  case mPort of
    Nothing -> pure []
    Just port -> do
      result <- try $ IDE.queryType port identifier
      case result of
        Left _ -> pure []
        Right response -> do
          let entries = extractTypeEntries response
          case Array.head entries of
            Nothing -> pure []
            Just entry ->
              case Components.extractPropsFromExpandedType entry.expandedType of
                Left _ -> pure []
                Right fields -> pure $ map recordFieldToCompletion fields

recordFieldToCompletion :: Components.RecordField -> CompletionItem
recordFieldToCompletion field =
  { label: field.name
  , kind: CompletionField
  , detail: Just field.fieldType
  , documentation: Nothing
  , insertText: Just (field.name <> ": ")
  }

type TypeEntry = { identifier :: String, module :: String, expandedType :: String }

extractTypeEntries :: Foreign -> Array TypeEntry
extractTypeEntries response =
  let
    r = (unsafeCoerce response) :: { result :: Array TypeEntry, resultType :: String }
  in
    if r.resultType == "success" then r.result else []

fieldToCompletion :: { field_name :: String, field_type :: String } -> CompletionItem
fieldToCompletion field =
  { label: field.field_name
  , kind: CompletionField
  , detail: Just field.field_type
  , documentation: Nothing
  , insertText: Just (field.field_name <> ": ")
  }

extractIdentifierBeforeCursor :: String -> Int -> Int -> Maybe String
extractIdentifierBeforeCursor content line char = do
  let lines = String.split (Pattern "\n") content
  currentLine <- Array.index lines line
  let beforeCursor = String.take char currentLine
  braceIdx <- lastIndexOfChar '{' beforeCursor
  let beforeBrace = String.trim $ String.take braceIdx beforeCursor
  extractLastWord beforeBrace

extractLastWord :: String -> Maybe String
extractLastWord str = do
  let words = String.split (Pattern " ") str
  let nonEmpty = Array.filter (not <<< String.null) words
  Array.last nonEmpty

lastIndexOfChar :: Char -> String -> Maybe Int
lastIndexOfChar c str = go (String.length str - 1)
  where
  go idx
    | idx < 0 = Nothing
    | otherwise =
        case CodeUnits.charAt idx str of
          Just ch | ch == c -> Just idx
          _ -> go (idx - 1)
