module Purslint.Plugin.React.Completion
  ( propsCompletionProvider
  , extractIdentifierBeforeCursor
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Aff (Aff, try)
import Effect.Class (liftEffect)
import Purslint.LSP.Types (CompletionItem, CompletionItemKind(..), CompletionProvider)
import Purslint.Plugin.React.Components as Components
import Purslint.Plugin.React.CursorContext as CursorContext
import Purslint.Plugin.React.IDE as IDE
import Purslint.Plugin.React.PropIndex as PropIndex

propsCompletionProvider :: PropIndex.PropsStore -> Effect (Maybe Int) -> CompletionProvider
propsCompletionProvider db getPort =
  { triggerCharacters: [ "{", "," ]
  , provide: \content line char -> do
      let ctx = CursorContext.analyzeContext content line char
      case ctx.position of
        CursorContext.FieldName ->
          let identifier = resolveIdentifier ctx content line char
          in case identifier of
            Nothing -> pure []
            Just ident -> do
              fields <- liftEffect $ PropIndex.lookupProps db ident
              case fields of
                [] -> onDemandRecordCompletion getPort ident
                _ -> pure $ map fieldToCompletion fields
        _ -> pure []
  }
  where
  resolveIdentifier ctx content line char =
    case ctx.parentContext >>= _.functionName of
      Just name -> Just name
      Nothing -> extractIdentifierBeforeCursor content line char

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
          let entries = IDE.extractPscIdeResult response :: Array { identifier :: String, module :: String, expandedType :: String }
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
