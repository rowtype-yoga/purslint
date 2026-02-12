module Purslint.Plugin.React.Schema
  ( initSchema
  ) where

import Prelude
import Effect (Effect)
import Purslint.Plugin.React.SQLite (Database, execSync)

initSchema :: Database -> Effect Unit
initSchema db = do
  createTypeCacheTable db
  createTypeCacheIndex db
  createDocCacheTable db
  createDocCacheIndex db

createTypeCacheTable :: Database -> Effect Unit
createTypeCacheTable db =
  execSync db
    """
    CREATE TABLE IF NOT EXISTS type_cache (
      identifier TEXT NOT NULL,
      module_name TEXT NOT NULL,
      expanded_type TEXT NOT NULL,
      defined_at_path TEXT NOT NULL,
      defined_at_start INTEGER NOT NULL,
      defined_at_end INTEGER NOT NULL,
      file_mtime INTEGER NOT NULL,
      cached_at INTEGER NOT NULL,
      PRIMARY KEY (identifier, module_name)
    )
    """

createTypeCacheIndex :: Database -> Effect Unit
createTypeCacheIndex db =
  execSync db "CREATE INDEX IF NOT EXISTS idx_type_cache_file ON type_cache(defined_at_path)"

createDocCacheTable :: Database -> Effect Unit
createDocCacheTable db =
  execSync db
    """
    CREATE TABLE IF NOT EXISTS doc_cache (
      identifier TEXT NOT NULL,
      module_name TEXT NOT NULL,
      file_path TEXT NOT NULL,
      documentation TEXT NOT NULL,
      examples TEXT NOT NULL,
      file_mtime INTEGER NOT NULL,
      cached_at INTEGER NOT NULL,
      PRIMARY KEY (identifier, module_name)
    )
    """

createDocCacheIndex :: Database -> Effect Unit
createDocCacheIndex db =
  execSync db "CREATE INDEX IF NOT EXISTS idx_doc_cache_file ON doc_cache(file_path)"
