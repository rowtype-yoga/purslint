module Purslint.Plugin.React.Components
  ( RecordField
  , parseRecordType
  , extractRecordFields
  ) where

import Prelude
import Data.Traversable (traverse)

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), indexOf, length, drop, take, trim)
import Data.String as String
import Data.String.CodeUnits as CodeUnits

-- | A record field with name and type
type RecordField =
  { name :: String
  , fieldType :: String
  }

-- | Parse a PureScript record type string into its fields
-- | Examples:
-- |   "{ label :: String }" -> [{ name: "label", fieldType: "String" }]
-- |   "{ a :: Int, b :: String }" -> [{ name: "a", fieldType: "Int" }, { name: "b", fieldType: "String" }]
parseRecordType :: String -> Either String (Array RecordField)
parseRecordType typeStr = do
  let trimmed = trim typeStr
  
  -- Check if it looks like a record type
  case indexOf (Pattern "{") trimmed, indexOf (Pattern "}") trimmed of
    Just startIdx, Just endIdx
      | startIdx < endIdx -> do
          let recordContent = trim $ take (endIdx - startIdx - 1) $ drop (startIdx + 1) trimmed
          if String.null recordContent then
            Right []
          else
            parseFields recordContent
    _, _ ->
      Left "Not a record type"

-- | Parse the content inside the record braces
parseFields :: String -> Either String (Array RecordField)
parseFields content = do
  let fields = splitFields content []
  traverse parseField fields

-- | Split on commas, accounting for nested types
splitFields :: String -> Array String -> Array String
splitFields str acc =
  case findNextComma str 0 0 of
    Just idx ->
      let
        field = trim $ take idx str
        rest = trim $ drop (idx + 1) str
      in
        if String.null rest then
          Array.snoc acc field
        else
          splitFields rest (Array.snoc acc field)
    Nothing ->
      Array.snoc acc (trim str)

-- | Find the next comma that's not nested in parentheses or braces
findNextComma :: String -> Int -> Int -> Maybe Int
findNextComma str idx depth =
  if idx >= length str then
    Nothing
  else
    let char = CodeUnits.charAt idx str
    in case char of
      Just '(' -> findNextComma str (idx + 1) (depth + 1)
      Just ')' -> findNextComma str (idx + 1) (depth - 1)
      Just '{' -> findNextComma str (idx + 1) (depth + 1)
      Just '}' -> findNextComma str (idx + 1) (depth - 1)
      Just ',' | depth == 0 -> Just idx
      Just _ -> findNextComma str (idx + 1) depth
      Nothing -> findNextComma str (idx + 1) depth

-- | Parse a single field: "name :: Type"
parseField :: String -> Either String RecordField
parseField fieldStr =
  case indexOf (Pattern "::") fieldStr of
    Just idx ->
      let
        name = trim $ take idx fieldStr
        fieldType = trim $ drop (idx + 2) fieldStr
      in
        if String.null name || String.null fieldType then
          Left $ "Invalid field: " <> fieldStr
        else
          Right { name, fieldType }
    Nothing ->
      Left $ "Field missing '::' separator: " <> fieldStr

-- | Extract record fields from a function type signature
-- | Looks for the first record type before an arrow (->)
extractRecordFields :: String -> Either String (Array RecordField)
extractRecordFields typeStr = do
  let trimmed = trim typeStr
  
  -- Find the first record type (before ->)
  case extractFirstRecord trimmed of
    Just recordStr -> parseRecordType recordStr
    Nothing -> Left "No record type found in signature"

-- | Extract the first record type from a type signature
extractFirstRecord :: String -> Maybe String
extractFirstRecord str = findRecord str 0 0

-- | Find a record type, handling nested braces
findRecord :: String -> Int -> Int -> Maybe String
findRecord str start idx =
  if idx >= length str then
    Nothing
  else
    let char = CodeUnits.charAt idx str
    in case char of
      Just '{' ->
        let endIdx = findMatchingBrace str (idx + 1) 1
        in case endIdx of
          Just end ->
            Just $ take (end + 1 - start) $ drop start str
          Nothing -> Nothing
      Just '-' ->
        -- Stop at arrow (->)
        case CodeUnits.charAt (idx + 1) str of
          Just '>' -> Nothing
          _ -> findRecord str start (idx + 1)
      Just _ -> findRecord str start (idx + 1)
      Nothing -> findRecord str start (idx + 1)

-- | Find the matching closing brace
findMatchingBrace :: String -> Int -> Int -> Maybe Int
findMatchingBrace str idx depth =
  if idx >= length str then
    Nothing
  else if depth == 0 then
    Just (idx - 1)
  else
    let char = CodeUnits.charAt idx str
    in case char of
      Just '{' -> findMatchingBrace str (idx + 1) (depth + 1)
      Just '}' -> findMatchingBrace str (idx + 1) (depth - 1)
      _ -> findMatchingBrace str (idx + 1) depth
