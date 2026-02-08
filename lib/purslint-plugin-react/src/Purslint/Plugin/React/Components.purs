module Purslint.Plugin.React.Components
  ( RecordField
  , parseRecordType
  , extractRecordFields
  , extractPropsFromExpandedType
  ) where

import Prelude
import Data.Traversable (traverse)

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), indexOf, length, drop, take, trim)
import Data.String as String
import Data.String.CodeUnits as CodeUnits

type RecordField =
  { name :: String
  , fieldType :: String
  }

parseRecordType :: String -> Either String (Array RecordField)
parseRecordType typeStr = do
  let trimmed = trim typeStr
  case indexOf (Pattern "{") trimmed of
    Just startIdx ->
      case findMatchingBrace trimmed (startIdx + 1) 1 of
        Just endIdx -> do
          let recordContent = trim $ take (endIdx - startIdx - 1) $ drop (startIdx + 1) trimmed
          if String.null recordContent then
            Right []
          else
            parseFields recordContent
        Nothing -> Left "Unmatched brace in record type"
    Nothing -> Left "Not a record type"

parseFields :: String -> Either String (Array RecordField)
parseFields content = do
  let fields = splitFields content []
  traverse parseField fields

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

extractRecordFields :: String -> Either String (Array RecordField)
extractRecordFields typeStr = do
  let trimmed = trim typeStr
  case extractFirstRecord trimmed of
    Just recordStr -> parseRecordType recordStr
    Nothing -> Left "No record type found in signature"

extractFirstRecord :: String -> Maybe String
extractFirstRecord str = findRecord str 0 0

findRecord :: String -> Int -> Int -> Maybe String
findRecord str start idx =
  if idx >= length str then
    Nothing
  else
    let char = CodeUnits.charAt idx str
    in case char of
      Just '{' ->
        case findMatchingBrace str (idx + 1) 1 of
          Just end ->
            Just $ take (end + 1 - start) $ drop start str
          Nothing -> Nothing
      Just '-' ->
        case CodeUnits.charAt (idx + 1) str of
          Just '>' -> Nothing
          _ -> findRecord str start (idx + 1)
      Just _ -> findRecord str start (idx + 1)
      Nothing -> findRecord str start (idx + 1)

findMatchingBrace :: String -> Int -> Int -> Maybe Int
findMatchingBrace str idx depth =
  if idx >= length str then
    Nothing
  else
    let char = CodeUnits.charAt idx str
    in case char of
      Just '{' -> findMatchingBrace str (idx + 1) (depth + 1)
      Just '}' | depth <= 1 -> Just idx
      Just '}' -> findMatchingBrace str (idx + 1) (depth - 1)
      _ -> findMatchingBrace str (idx + 1) depth

extractPropsFromExpandedType :: String -> Either String (Array RecordField)
extractPropsFromExpandedType expandedType = do
  let trimmed = trim expandedType
  case findLastRecordBeforeConstraintArrow trimmed of
    Just recordStr -> parseRecordType recordStr
    Nothing ->
      case extractFirstRecord trimmed of
        Just recordStr -> parseRecordType recordStr
        Nothing -> Left "No props record found in expanded type"

findLastRecordBeforeConstraintArrow :: String -> Maybe String
findLastRecordBeforeConstraintArrow str = go 0 Nothing
  where
  go idx lastFound
    | idx >= length str = lastFound
    | otherwise =
        let char = CodeUnits.charAt idx str
        in case char of
          Just '{' ->
            case findMatchingBrace str (idx + 1) 1 of
              Just end ->
                let record = take (end - idx + 1) (drop idx str)
                in go (end + 1) (Just record)
              Nothing -> lastFound
          Just '\x21D2' -> lastFound
          _ -> go (idx + 1) lastFound
