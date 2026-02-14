module Purslint.Plugin.YogaPostgres.SqlToken where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as SCU
import Purslint.Plugin.YogaPostgres.KnownFunctions (knownKeywords, knownSymbolicOperators)

data SqlToken
  = TIdent String
  | TParam String
  | TNumber String
  | TStringLit String
  | TOperator String
  | TKeyword String
  | TFunction String
  | TLParen
  | TRParen
  | TStar
  | TComma
  | TDot
  | TUnknown String

derive instance eqSqlToken :: Eq SqlToken

instance showSqlToken :: Show SqlToken where
  show = case _ of
    TIdent s -> "(TIdent " <> show s <> ")"
    TParam s -> "(TParam " <> show s <> ")"
    TNumber s -> "(TNumber " <> show s <> ")"
    TStringLit s -> "(TStringLit " <> show s <> ")"
    TOperator s -> "(TOperator " <> show s <> ")"
    TKeyword s -> "(TKeyword " <> show s <> ")"
    TFunction s -> "(TFunction " <> show s <> ")"
    TLParen -> "TLParen"
    TRParen -> "TRParen"
    TStar -> "TStar"
    TComma -> "TComma"
    TDot -> "TDot"
    TUnknown s -> "(TUnknown " <> show s <> ")"

tokenize :: String -> Array SqlToken
tokenize input = go (SCU.toCharArray input) []
  where
  go :: Array Char -> Array SqlToken -> Array SqlToken
  go chars acc = case Array.uncons chars of
    Nothing -> acc
    Just { head: c, tail: rest }
      | isSpace c -> go rest acc
      | c == '(' -> go rest (Array.snoc acc TLParen)
      | c == ')' -> go rest (Array.snoc acc TRParen)
      | c == ',' -> go rest (Array.snoc acc TComma)
      | c == '*' -> go rest (Array.snoc acc TStar)
      | c == '.' -> go rest (Array.snoc acc TDot)
      | c == '\'' -> do
          let strResult = readStringLit rest
          go strResult.rest (Array.snoc acc (TStringLit strResult.value))
      | c == '$' -> do
          let paramResult = readWord rest
          go paramResult.rest (Array.snoc acc (TParam paramResult.value))
      | isDigit c -> do
          let numResult = readNumber chars
          go numResult.rest (Array.snoc acc (TNumber numResult.value))
      | isOperatorChar c -> do
          let opResult = readOperator chars
          let tok = classifyOperator opResult.value
          go opResult.rest (Array.snoc acc tok)
      | isWordStart c -> do
          let wordResult = readWord chars
          let upper = String.toUpper wordResult.value
          let nextNonSpace = skipSpaces wordResult.rest
          let isFunc = case Array.head nextNonSpace of
                Just '(' -> true
                _ -> false
          let tok
                | Set.member upper knownKeywords = TKeyword wordResult.value
                | isFunc = TFunction wordResult.value
                | otherwise = TIdent wordResult.value
          go wordResult.rest (Array.snoc acc tok)
      | otherwise -> go rest (Array.snoc acc (TUnknown (SCU.singleton c)))

isSpace :: Char -> Boolean
isSpace c = c == ' ' || c == '\t' || c == '\n' || c == '\r'

isDigit :: Char -> Boolean
isDigit c = c >= '0' && c <= '9'

isAlpha :: Char -> Boolean
isAlpha c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

isWordStart :: Char -> Boolean
isWordStart c = isAlpha c || c == '_'

isWordChar :: Char -> Boolean
isWordChar c = isAlpha c || isDigit c || c == '_'

isOperatorChar :: Char -> Boolean
isOperatorChar c =
  c == '=' || c == '<' || c == '>' || c == '!' ||
  c == '@' || c == '?' || c == '~' || c == '#' ||
  c == '|' || c == '&' || c == '+' || c == '-' ||
  c == '/' || c == '%' || c == '^' || c == ':'

type ReadResult =
  { value :: String
  , rest :: Array Char
  }

readWord :: Array Char -> ReadResult
readWord chars = do
  let taken = Array.takeWhile isWordChar chars
  let remaining = Array.drop (Array.length taken) chars
  { value: SCU.fromCharArray taken, rest: remaining }

readNumber :: Array Char -> ReadResult
readNumber chars = do
  let isNumChar c = isDigit c || c == '.'
  let taken = Array.takeWhile isNumChar chars
  let remaining = Array.drop (Array.length taken) chars
  { value: SCU.fromCharArray taken, rest: remaining }

readOperator :: Array Char -> ReadResult
readOperator chars = do
  let taken = Array.takeWhile isOperatorChar chars
  let remaining = Array.drop (Array.length taken) chars
  { value: SCU.fromCharArray taken, rest: remaining }

readStringLit :: Array Char -> ReadResult
readStringLit chars = readStr chars []
  where
  readStr cs acc = case Array.uncons cs of
    Nothing -> { value: SCU.fromCharArray acc, rest: [] }
    Just { head, tail }
      | head == '\'' -> case Array.head tail of
          Just '\'' -> readStr (Array.drop 1 tail) (Array.snoc acc '\'')
          _ -> { value: SCU.fromCharArray acc, rest: tail }
      | otherwise -> readStr tail (Array.snoc acc head)

skipSpaces :: Array Char -> Array Char
skipSpaces = Array.dropWhile isSpace

classifyOperator :: String -> SqlToken
classifyOperator op
  | Set.member op knownSymbolicOperators = TOperator op
  | otherwise = TUnknown op
