module Purslint.Plugin.React.PropIndex
  ( mkStore
  , insertPropsBatch
  , lookupProps
  , lookupFieldType
  , clearIdentifier
  , cacheFunctionDoc
  , lookupFunctionDoc
  , lookupTypeInfo
  , cacheTypeInfo
  , TypeEntry
  , CachedDoc
  , PropInsert
  , PropsStore
  , PropRow
  ) where

import Prelude
import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\), type (/\))
import Effect (Effect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (unsafeToForeign)
import Purslint.Plugin.React.FileStats (getFileMtime, fileExists)
import Purslint.Plugin.React.SQLite (Database, openDatabase, prepareStatement, queryStatement, runStatement)
import Purslint.Plugin.React.Schema (initSchema)
import Unsafe.Coerce (unsafeCoerce)

type PropRow = { field_name :: String, field_type :: String }
type CachedDoc = { documentation :: String, examples :: String }
type PropInsert = { identifier :: String, moduleName :: String, fieldName :: String, fieldType :: String }

type TypeEntry =
  { identifier :: String
  , module :: String
  , expandedType :: String
  , definedAt :: { name :: String, start :: Array Int, end :: Array Int }
  }

type PropsStore =
  { props :: Ref (Map String (Array PropRow))
  , docs :: Ref (Map (String /\ String) CachedDoc)
  , db :: Database
  }

mkStore :: Effect PropsStore
mkStore = do
  let dbPath = ensureDatabaseDir
  dbPathStr <- dbPath
  db <- openDatabase dbPathStr
  initSchema db
  props <- Ref.new Map.empty
  docs <- Ref.new Map.empty
  pure { props, docs, db }

foreign import ensureDatabaseDir :: Effect String

insertPropsBatch :: Array PropInsert -> PropsStore -> Effect Unit
insertPropsBatch inserts store = do
  m <- Ref.read store.props
  when (Map.size m > 1000) do
    Ref.write Map.empty store.props
  Ref.modify_ (insertAll inserts) store.props
  where
  insertAll props m = Array.foldl
    ( \acc prop ->
        Map.alter (addField { field_name: prop.fieldName, field_type: prop.fieldType }) prop.identifier acc
    )
    m
    props
  addField field = case _ of
    Nothing -> Just [ field ]
    Just existing -> Just (Array.snoc existing field)

lookupProps :: PropsStore -> String -> Effect (Array PropRow)
lookupProps store identifier = do
  m <- Ref.read store.props
  pure case Map.lookup identifier m of
    Nothing -> []
    Just fields -> fields

lookupFieldType :: PropsStore -> String -> String -> Effect (Maybe String)
lookupFieldType store identifier fieldName = do
  fields <- lookupProps store identifier
  pure case Array.find (\f -> f.field_name == fieldName) fields of
    Nothing -> Nothing
    Just field -> Just field.field_type

clearIdentifier :: String -> String -> PropsStore -> Effect Unit
clearIdentifier identifier _ store =
  Ref.modify_ (Map.delete identifier) store.props

lookupFunctionDoc :: PropsStore -> String -> String -> Effect (Maybe CachedDoc)
lookupFunctionDoc store identifier moduleName = do
  -- L1: Check in-memory cache
  m <- Ref.read store.docs
  case Map.lookup (identifier /\ moduleName) m of
    Just cached -> pure $ Just cached
    Nothing -> do
      -- L2: Check database cache
      let sql = "SELECT file_path, documentation, examples, file_mtime FROM doc_cache WHERE identifier = ? AND module_name = ?"
      stmt <- prepareStatement store.db sql
      rows <- queryStatement stmt [ unsafeToForeign identifier, unsafeToForeign moduleName ]
      case Array.head rows of
        Nothing -> pure Nothing
        Just row -> do
          let r = unsafeCoerce row :: { file_path :: String, documentation :: String, examples :: String, file_mtime :: Int }
          -- Validate file hasn't changed
          exists <- fileExists r.file_path
          if not exists then pure Nothing
          else do
            currentMtime <- getFileMtime r.file_path
            if currentMtime /= r.file_mtime then do
              log $ "⚠️  Cache stale for " <> identifier <> " (mtime changed)"
              pure Nothing
            else do
              log $ "⚡ Turso cache HIT for " <> identifier
              let cached = { documentation: r.documentation, examples: r.examples }
              -- Populate L1 cache
              Ref.modify_ (Map.insert (identifier /\ moduleName) cached) store.docs
              pure $ Just cached

cacheFunctionDoc :: String -> String -> String -> String -> String -> PropsStore -> Effect Unit
cacheFunctionDoc identifier moduleName filePath documentation examples store = do
  currentMtime <- getFileMtime filePath
  let cachedAt = 0
  let sql = "INSERT OR REPLACE INTO doc_cache (identifier, module_name, file_path, documentation, examples, file_mtime, cached_at) VALUES (?, ?, ?, ?, ?, ?, ?)"
  stmt <- prepareStatement store.db sql
  runStatement stmt
    [ unsafeToForeign identifier
    , unsafeToForeign moduleName
    , unsafeToForeign filePath
    , unsafeToForeign documentation
    , unsafeToForeign examples
    , unsafeToForeign currentMtime
    , unsafeToForeign cachedAt
    ]
  -- Update L1 cache
  Ref.modify_ (Map.insert (identifier /\ moduleName) { documentation, examples }) store.docs

lookupTypeInfo :: PropsStore -> String -> String -> Effect (Maybe TypeEntry)
lookupTypeInfo store identifier moduleName = do
  let sql = "SELECT identifier, module_name, expanded_type, defined_at_path, defined_at_start, defined_at_end, file_mtime FROM type_cache WHERE identifier = ? AND module_name = ?"
  stmt <- prepareStatement store.db sql
  rows <- queryStatement stmt [ unsafeToForeign identifier, unsafeToForeign moduleName ]
  case Array.head rows of
    Nothing -> pure Nothing
    Just row -> do
      let r = unsafeCoerce row :: { identifier :: String, module_name :: String, expanded_type :: String, defined_at_path :: String, defined_at_start :: Int, defined_at_end :: Int, file_mtime :: Int }
      -- Validate file hasn't changed
      exists <- fileExists r.defined_at_path
      if not exists then pure Nothing
      else do
        currentMtime <- getFileMtime r.defined_at_path
        if currentMtime /= r.file_mtime then do
          log $ "⚠️  Type cache stale for " <> identifier <> " (mtime changed)"
          pure Nothing
        else do
          log $ "⚡ Type cache HIT for " <> identifier
          pure $ Just
            { identifier: r.identifier
            , module: r.module_name
            , expandedType: r.expanded_type
            , definedAt: { name: r.defined_at_path, start: [ r.defined_at_start ], end: [ r.defined_at_end ] }
            }

cacheTypeInfo :: TypeEntry -> PropsStore -> Effect Unit
cacheTypeInfo entry store = do
  currentMtime <- getFileMtime entry.definedAt.name
  let cachedAt = 0
  let startLine = Array.index entry.definedAt.start 0
  let endLine = Array.index entry.definedAt.end 0
  case startLine /\ endLine of
    Just s /\ Just e -> do
      let sql = "INSERT OR REPLACE INTO type_cache (identifier, module_name, expanded_type, defined_at_path, defined_at_start, defined_at_end, file_mtime, cached_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
      stmt <- prepareStatement store.db sql
      runStatement stmt
        [ unsafeToForeign entry.identifier
        , unsafeToForeign entry.module
        , unsafeToForeign entry.expandedType
        , unsafeToForeign entry.definedAt.name
        , unsafeToForeign s
        , unsafeToForeign e
        , unsafeToForeign currentMtime
        , unsafeToForeign cachedAt
        ]
      log $ "📦 Cached type for " <> entry.identifier
    _ -> pure unit

log :: String -> Effect Unit
log msg = Console.error $ "[purslint-cache] " <> msg
