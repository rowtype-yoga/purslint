module Purslint.Plugin.React.PropIndex
  ( initDb
  , insertProp
  , lookupProps
  , lookupFieldType
  , clearIdentifier
  , cacheFunctionDoc
  , lookupFunctionDoc
  , CachedDoc
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign (Foreign, unsafeToForeign)
import Purslint.Plugin.React.SQLite as SQLite
import Unsafe.Coerce (unsafeCoerce)

foreign import ensureDir :: String -> Effect Unit

initDb :: String -> Effect SQLite.Database
initDb path = do
  ensureDir path
  db <- SQLite.open path
  SQLite.exec createPropsTableSQL db
  SQLite.exec createDocsTableSQL db
  pure db
  where
  createPropsTableSQL = "CREATE TABLE IF NOT EXISTS component_props (identifier TEXT NOT NULL, module TEXT NOT NULL, field_name TEXT NOT NULL, field_type TEXT NOT NULL, PRIMARY KEY (identifier, module, field_name))"
  createDocsTableSQL = "CREATE TABLE IF NOT EXISTS function_docs (identifier TEXT NOT NULL, module TEXT NOT NULL, file_path TEXT NOT NULL, documentation TEXT NOT NULL, examples TEXT NOT NULL, PRIMARY KEY (identifier, module))"

insertProp :: String -> String -> String -> String -> SQLite.Database -> Effect Unit
insertProp identifier moduleName fieldName fieldType db = do
  stmt <- SQLite.prepare insertSQL db
  SQLite.stmtRun [ unsafeToForeign identifier, unsafeToForeign moduleName, unsafeToForeign fieldName, unsafeToForeign fieldType ] stmt
  where
  insertSQL = "INSERT OR REPLACE INTO component_props (identifier, module, field_name, field_type) VALUES (?, ?, ?, ?)"

clearIdentifier :: String -> String -> SQLite.Database -> Effect Unit
clearIdentifier identifier moduleName db = do
  stmt <- SQLite.prepare "DELETE FROM component_props WHERE identifier = ? AND module = ?" db
  SQLite.stmtRun [ unsafeToForeign identifier, unsafeToForeign moduleName ] stmt

type PropRow = { field_name :: String, field_type :: String }

lookupProps :: SQLite.Database -> String -> Effect (Array PropRow)
lookupProps db identifier = do
  stmt <- SQLite.prepare "SELECT field_name, field_type FROM component_props WHERE identifier = ?" db
  rows <- SQLite.stmtAll [ unsafeToForeign identifier ] stmt
  pure $ map (unsafeCoerce :: Foreign -> PropRow) rows

lookupFieldType :: SQLite.Database -> String -> String -> Effect (Maybe String)
lookupFieldType db identifier fieldName = do
  stmt <- SQLite.prepare "SELECT field_type FROM component_props WHERE identifier = ? AND field_name = ?" db
  rows <- SQLite.stmtAll [ unsafeToForeign identifier, unsafeToForeign fieldName ] stmt
  pure case Array.head rows of
    Nothing -> Nothing
    Just row -> Just (unsafeCoerce row :: { field_type :: String }).field_type

type CachedDoc = { documentation :: String, examples :: String }

cacheFunctionDoc :: String -> String -> String -> String -> String -> SQLite.Database -> Effect Unit
cacheFunctionDoc identifier moduleName filePath documentation examples db = do
  stmt <- SQLite.prepare insertDocSQL db
  SQLite.stmtRun [ unsafeToForeign identifier, unsafeToForeign moduleName, unsafeToForeign filePath, unsafeToForeign documentation, unsafeToForeign examples ] stmt
  where
  insertDocSQL = "INSERT OR REPLACE INTO function_docs (identifier, module, file_path, documentation, examples) VALUES (?, ?, ?, ?, ?)"

lookupFunctionDoc :: SQLite.Database -> String -> String -> Effect (Maybe CachedDoc)
lookupFunctionDoc db identifier moduleName = do
  stmt <- SQLite.prepare "SELECT documentation, examples FROM function_docs WHERE identifier = ? AND module = ?" db
  rows <- SQLite.stmtAll [ unsafeToForeign identifier, unsafeToForeign moduleName ] stmt
  pure case Array.head rows of
    Nothing -> Nothing
    Just row -> Just $ unsafeCoerce row
