module Purslint.Plugin.React.PropIndex
  ( initDb
  , insertProp
  , insertPropsBatch
  , lookupProps
  , lookupFieldType
  , clearIdentifier
  , cacheFunctionDoc
  , lookupFunctionDoc
  , CachedDoc
  , PropInsert
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Traversable (for_)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Foreign (Foreign, unsafeToForeign)
import Purslint.Plugin.React.SQLite as SQLite
import Unsafe.Coerce (unsafeCoerce)

foreign import ensureDir :: String -> Effect Unit

initDb :: String -> Aff SQLite.Database
initDb path = do
  liftEffect $ ensureDir path
  db <- SQLite.open path
  SQLite.exec createPropsTableSQL db
  SQLite.exec createDocsTableSQL db
  pure db
  where
  createPropsTableSQL = "CREATE TABLE IF NOT EXISTS component_props (identifier TEXT NOT NULL, module TEXT NOT NULL, field_name TEXT NOT NULL, field_type TEXT NOT NULL, PRIMARY KEY (identifier, module, field_name))"
  createDocsTableSQL = "CREATE TABLE IF NOT EXISTS function_docs (identifier TEXT NOT NULL, module TEXT NOT NULL, file_path TEXT NOT NULL, documentation TEXT NOT NULL, examples TEXT NOT NULL, PRIMARY KEY (identifier, module))"

insertProp :: String -> String -> String -> String -> SQLite.Database -> Aff Unit
insertProp identifier moduleName fieldName fieldType db = do
  stmt <- SQLite.prepare insertSQL db
  SQLite.stmtRun [ unsafeToForeign identifier, unsafeToForeign moduleName, unsafeToForeign fieldName, unsafeToForeign fieldType ] stmt
  where
  insertSQL = "INSERT OR REPLACE INTO component_props (identifier, module, field_name, field_type) VALUES (?, ?, ?, ?)"

type PropInsert = { identifier :: String, moduleName :: String, fieldName :: String, fieldType :: String }

insertPropsBatch :: Array PropInsert -> SQLite.Database -> Aff Unit
insertPropsBatch props db = do
  SQLite.exec "BEGIN TRANSACTION" db
  stmt <- SQLite.prepare insertSQL db
  for_ props \prop ->
    SQLite.stmtRun [ unsafeToForeign prop.identifier, unsafeToForeign prop.moduleName, unsafeToForeign prop.fieldName, unsafeToForeign prop.fieldType ] stmt
  SQLite.exec "COMMIT" db
  where
  insertSQL = "INSERT OR REPLACE INTO component_props (identifier, module, field_name, field_type) VALUES (?, ?, ?, ?)"

clearIdentifier :: String -> String -> SQLite.Database -> Aff Unit
clearIdentifier identifier moduleName db = do
  stmt <- SQLite.prepare "DELETE FROM component_props WHERE identifier = ? AND module = ?" db
  SQLite.stmtRun [ unsafeToForeign identifier, unsafeToForeign moduleName ] stmt

type PropRow = { field_name :: String, field_type :: String }

lookupProps :: SQLite.Database -> String -> Aff (Array PropRow)
lookupProps db identifier = do
  stmt <- SQLite.prepare "SELECT field_name, field_type FROM component_props WHERE identifier = ?" db
  rows <- SQLite.stmtAll [ unsafeToForeign identifier ] stmt
  pure $ map (unsafeCoerce :: Foreign -> PropRow) rows

lookupFieldType :: SQLite.Database -> String -> String -> Aff (Maybe String)
lookupFieldType db identifier fieldName = do
  stmt <- SQLite.prepare "SELECT field_type FROM component_props WHERE identifier = ? AND field_name = ?" db
  rows <- SQLite.stmtAll [ unsafeToForeign identifier, unsafeToForeign fieldName ] stmt
  pure case Array.head rows of
    Nothing -> Nothing
    Just row -> Just (unsafeCoerce row :: { field_type :: String }).field_type

type CachedDoc = { documentation :: String, examples :: String }

cacheFunctionDoc :: String -> String -> String -> String -> String -> SQLite.Database -> Aff Unit
cacheFunctionDoc identifier moduleName filePath documentation examples db = do
  stmt <- SQLite.prepare insertDocSQL db
  SQLite.stmtRun [ unsafeToForeign identifier, unsafeToForeign moduleName, unsafeToForeign filePath, unsafeToForeign documentation, unsafeToForeign examples ] stmt
  where
  insertDocSQL = "INSERT OR REPLACE INTO function_docs (identifier, module, file_path, documentation, examples) VALUES (?, ?, ?, ?, ?)"

lookupFunctionDoc :: SQLite.Database -> String -> String -> Aff (Maybe CachedDoc)
lookupFunctionDoc db identifier moduleName = do
  stmt <- SQLite.prepare "SELECT documentation, examples FROM function_docs WHERE identifier = ? AND module = ?" db
  rows <- SQLite.stmtAll [ unsafeToForeign identifier, unsafeToForeign moduleName ] stmt
  pure case Array.head rows of
    Nothing -> Nothing
    Just row -> Just $ unsafeCoerce row
