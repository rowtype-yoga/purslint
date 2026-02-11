module Purslint.Plugin.React.PropIndex
  ( mkStore
  , insertPropsBatch
  , lookupProps
  , lookupFieldType
  , clearIdentifier
  , cacheFunctionDoc
  , lookupFunctionDoc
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
import Effect.Ref (Ref)
import Effect.Ref as Ref

type PropRow = { field_name :: String, field_type :: String }
type CachedDoc = { documentation :: String, examples :: String }
type PropInsert = { identifier :: String, moduleName :: String, fieldName :: String, fieldType :: String }

type PropsStore =
  { props :: Ref (Map String (Array PropRow))
  , docs :: Ref (Map (String /\ String) CachedDoc)
  }

mkStore :: Effect PropsStore
mkStore = do
  props <- Ref.new Map.empty
  docs <- Ref.new Map.empty
  pure { props, docs }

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

cacheFunctionDoc :: String -> String -> String -> String -> String -> PropsStore -> Effect Unit
cacheFunctionDoc identifier moduleName _ documentation examples store =
  Ref.modify_ (Map.insert (identifier /\ moduleName) { documentation, examples }) store.docs

lookupFunctionDoc :: PropsStore -> String -> String -> Effect (Maybe CachedDoc)
lookupFunctionDoc store identifier moduleName = do
  m <- Ref.read store.docs
  pure $ Map.lookup (identifier /\ moduleName) m
