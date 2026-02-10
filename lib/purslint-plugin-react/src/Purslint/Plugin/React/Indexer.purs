module Purslint.Plugin.React.Indexer
  ( indexFileImports
  , parseImports
  , ImportInfo
  ) where

import Prelude
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import Data.Traversable (for, for_)
import Effect.Aff (Aff, try)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Foreign (Foreign)
import Purslint.Plugin.React.Components (extractPropsFromExpandedType)
import Purslint.Plugin.React.IDE as IDE
import Purslint.Plugin.React.PropIndex as PropIndex
import Purslint.Plugin.React.SQLite as SQLite
import Unsafe.Coerce (unsafeCoerce)

indexFileImports :: SQLite.Database -> Int -> String -> Aff Unit
indexFileImports db port content = do
  let imports = parseImports content
  log $ "Indexing " <> show (Array.length imports) <> " imports on port " <> show port

  -- Collect all props to insert in a batch
  allProps <- Array.concat <$> for imports \imp -> do
    result <- try $ IDE.queryTypeInModule port imp.identifier imp.moduleName
    case result of
      Left err -> do
        log $ "Failed to query " <> imp.identifier <> " in " <> imp.moduleName <> ": " <> show err
        pure []
      Right response -> do
        let entries = extractComponentEntries response
        when (Array.length entries > 0) do
          log $ imp.identifier <> ": " <> show (Array.length entries) <> " entries, " <> show (Array.length (Array.concatMap _.fields entries)) <> " fields"
        pure $ Array.concatMap
          ( \entry ->
              map (\field -> { identifier: entry.identifier, moduleName: entry.moduleName, fieldName: field.name, fieldType: field.fieldType }) entry.fields
          )
          entries

  -- Batch insert all props at once
  when (Array.length allProps > 0) do
    PropIndex.insertPropsBatch allProps db
    log $ "Batch inserted " <> show (Array.length allProps) <> " props"
  where
  log msg = liftEffect $ Console.error $ "[purslint-indexer] " <> msg

type ImportInfo = { moduleName :: String, identifier :: String }

parseImports :: String -> Array ImportInfo
parseImports content = do
  let lines = String.split (Pattern "\n") content
  Array.concatMap parseImportLine lines

parseImportLine :: String -> Array ImportInfo
parseImportLine line = do
  let trimmed = String.trim line
  case String.stripPrefix (Pattern "import ") trimmed of
    Nothing -> []
    Just rest ->
      let
        parts = String.split (Pattern " ") rest
      in
        case Array.head parts of
          Nothing -> []
          Just moduleName ->
            case extractExplicitImports rest of
              Just identifiers -> map ({ moduleName, identifier: _ }) identifiers
              Nothing ->
                [ { moduleName, identifier: moduleLastPart moduleName } ]

extractExplicitImports :: String -> Maybe (Array String)
extractExplicitImports str =
  case String.indexOf (Pattern "(") str of
    Nothing -> Nothing
    Just openIdx ->
      case String.indexOf (Pattern ")") str of
        Nothing -> Nothing
        Just closeIdx ->
          let
            inner = String.take (closeIdx - openIdx - 1) $ String.drop (openIdx + 1) str
            parts = String.split (Pattern ",") inner
            cleaned = Array.mapMaybe cleanImportName parts
          in
            Just cleaned

cleanImportName :: String -> Maybe String
cleanImportName s =
  let
    trimmed = String.trim s
  in
    if String.null trimmed then Nothing
    else if String.take 1 trimmed == "(" then Nothing
    else if String.take 5 trimmed == "class" then Nothing
    else if String.take 4 trimmed == "type" then Nothing
    else case String.indexOf (Pattern "(") trimmed of
      Just parenIdx -> Just (String.trim (String.take parenIdx trimmed))
      Nothing -> Just trimmed

moduleLastPart :: String -> String
moduleLastPart moduleName =
  case Array.last $ String.split (Pattern ".") moduleName of
    Just p -> String.toLower (String.take 1 p) <> String.drop 1 p
    Nothing -> moduleName

type ComponentEntry =
  { identifier :: String
  , moduleName :: String
  , fields :: Array { name :: String, fieldType :: String }
  }

extractComponentEntries :: Foreign -> Array ComponentEntry
extractComponentEntries response =
  let
    r = (unsafeCoerce response) :: { result :: Array { identifier :: String, module :: String, expandedType :: String }, resultType :: String }
  in
    if r.resultType /= "success" then []
    else Array.mapMaybe toComponentEntry r.result

toComponentEntry :: { identifier :: String, module :: String, expandedType :: String } -> Maybe ComponentEntry
toComponentEntry entry =
  case extractPropsFromExpandedType entry.expandedType of
    Right fields | Array.length fields > 0 ->
      Just { identifier: entry.identifier, moduleName: entry.module, fields }
    _ -> Nothing
