module Purslint.Plugin.React.CursorContext
  ( CursorPosition(..)
  , ContextResult
  , analyzeContext
  ) where

import Prelude
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..))
import Data.String as String
import PureScript.CST.Lexer as Lexer
import PureScript.CST.TokenStream (TokenStep(..), TokenStream, step)
import PureScript.CST.Types (Token(..))

data CursorPosition = FieldName | FieldValue | AfterHash | FunctionArg | Other

derive instance Eq CursorPosition

instance Show CursorPosition where
  show FieldName = "FieldName"
  show FieldValue = "FieldValue"
  show AfterHash = "AfterHash"
  show FunctionArg = "FunctionArg"
  show Other = "Other"

type ContextResult =
  { position :: CursorPosition
  , functionName :: Maybe String
  , fieldName :: Maybe String
  , argIndex :: Int
  , isPiped :: Boolean
  , parentContext :: Maybe { functionName :: Maybe String, argIndex :: Int }
  }

analyzeContext :: String -> Int -> Int -> ContextResult
analyzeContext content line char = do
  let textUpToCursor = truncateAtCursor content line char
  let tokenStream = Lexer.lex textUpToCursor
  walkTokens tokenStream initState

type FnContext =
  { position :: CursorPosition
  , functionName :: Maybe String
  , argIndex :: Int
  , isPiped :: Boolean
  }

type WalkState =
  { braceDepth :: Int
  , parenDepth :: Int
  , squareBracketDepth :: Int
  , position :: CursorPosition
  , functionName :: Maybe String
  , argIndex :: Int
  , isPiped :: Boolean
  , lastIdent :: Maybe String
  , fieldName :: Maybe String
  , identBeforeHash :: Maybe String
  , stack :: Array FnContext
  }

initState :: WalkState
initState =
  { braceDepth: 0
  , parenDepth: 0
  , squareBracketDepth: 0
  , position: Other
  , functionName: Nothing
  , argIndex: 0
  , isPiped: false
  , lastIdent: Nothing
  , fieldName: Nothing
  , identBeforeHash: Nothing
  , stack: []
  }

pushContext :: WalkState -> WalkState
pushContext st = st
  { stack = Array.snoc st.stack { position: st.position, functionName: st.functionName, argIndex: st.argIndex, isPiped: st.isPiped }
  , position = Other
  , functionName = Nothing
  , argIndex = 0
  , isPiped = false
  }

popContext :: WalkState -> WalkState
popContext st = case Array.last st.stack of
  Nothing -> st
  Just saved -> st
    { stack = Array.dropEnd 1 st.stack
    , position = saved.position
    , functionName = saved.functionName
    , argIndex = saved.argIndex + 1
    , isPiped = saved.isPiped
    }

walkTokens :: TokenStream -> WalkState -> ContextResult
walkTokens stream st = case step stream of
  TokenEOF _ _ -> toResult st
  TokenError _ _ _ _ -> toResult st
  TokenCons tok _ next _ -> walkToken tok.value next st

walkToken :: Token -> TokenStream -> WalkState -> ContextResult
walkToken t next st = case t of
  TokLeftBrace -> do
    let pushed = pushContext st
    walkTokens next pushed
      { braceDepth = st.braceDepth + 1
      , position = FieldName
      , functionName = st.lastIdent
      }
  TokRightBrace -> do
    let newDepth = max 0 (st.braceDepth - 1)
    walkTokens next (popContext st) { braceDepth = newDepth }
  TokComma | st.braceDepth > 0 ->
    walkTokens next (st { position = FieldName, functionName = Nothing, argIndex = 0, fieldName = Nothing })
  TokOperator Nothing ":" | st.braceDepth > 0 ->
    walkTokens next (st { position = FieldValue, fieldName = st.lastIdent })
  TokOperator _ op | st.braceDepth == 0 -> handleOperator op next st
  TokLeftParen ->
    walkTokens next (pushContext st) { parenDepth = st.parenDepth + 1 }
  TokRightParen -> do
    let newDepth = max 0 (st.parenDepth - 1)
    walkTokens next (popContext st) { parenDepth = newDepth }
  TokLeftSquare ->
    walkTokens next (pushContext st) { squareBracketDepth = st.squareBracketDepth + 1 }
  TokRightSquare -> do
    let newDepth = max 0 (st.squareBracketDepth - 1)
    walkTokens next (popContext st) { squareBracketDepth = newDepth }
  TokLowerName _ name -> handleIdent name next st
  TokUpperName _ name -> handleIdent name next st
  TokString _ _ -> incrementIfArg next st
  TokRawString _ -> incrementIfArg next st
  TokChar _ _ -> incrementIfArg next st
  TokInt _ _ -> incrementIfArg next st
  TokNumber _ _ -> incrementIfArg next st
  TokHole _ -> incrementIfArg next st
  TokLayoutStart _ -> walkTokens next st
  TokLayoutSep _ ->
    walkTokens next (st { position = Other, functionName = Nothing, argIndex = 0, isPiped = false })
  TokLayoutEnd _ -> walkTokens next st
  TokEquals ->
    walkTokens next (st { position = Other, functionName = Nothing, argIndex = 0, isPiped = false })
  TokOperator _ "=" ->
    walkTokens next (st { position = Other, functionName = Nothing, argIndex = 0, isPiped = false })
  _ | st.braceDepth > 0 -> case st.position of
    FieldValue -> walkTokens next st
    _ -> walkTokens next (st { position = Other })
  _ -> walkTokens next st

handleOperator :: String -> TokenStream -> WalkState -> ContextResult
handleOperator op next st = case op of
  "#" -> walkTokens next st
    { position = AfterHash
    , isPiped = true
    , identBeforeHash = st.lastIdent
    , functionName = Nothing
    , argIndex = 0
    }
  "<#>" -> walkTokens next st
    { position = AfterHash
    , isPiped = true
    , identBeforeHash = st.lastIdent
    , functionName = Nothing
    , argIndex = 0
    }
  ":" -> walkTokens next st
  _ -> walkTokens next st
    { position = Other
    , functionName = Nothing
    , argIndex = 0
    , isPiped = false
    }

handleIdent :: String -> TokenStream -> WalkState -> ContextResult
handleIdent name next st = case st.position of
  FieldName ->
    walkTokens next (st { lastIdent = Just name })
  AfterHash -> walkTokens next st
    { position = FunctionArg
    , functionName = Just name
    , lastIdent = Just name
    }
  FunctionArg ->
    walkTokens next (st { argIndex = st.argIndex + 1, lastIdent = Just name })
  _ -> walkTokens next st
    { position = FunctionArg
    , functionName = Just name
    , argIndex = 0
    , lastIdent = Just name
    }

incrementIfArg :: TokenStream -> WalkState -> ContextResult
incrementIfArg next st = case st.position of
  FunctionArg -> walkTokens next (st { argIndex = st.argIndex + 1 })
  _ -> walkTokens next st

toResult :: WalkState -> ContextResult
toResult st =
  { position: st.position
  , functionName: st.functionName
  , fieldName: st.fieldName
  , argIndex: st.argIndex
  , isPiped: st.isPiped
  , parentContext: map (\s -> { functionName: s.functionName, argIndex: s.argIndex }) (Array.last st.stack)
  }

truncateAtCursor :: String -> Int -> Int -> String
truncateAtCursor content line char = do
  let lines = String.split (Pattern "\n") content
  let prefix = Array.take line lines
  case Array.index lines line of
    Nothing -> String.joinWith "\n" prefix
    Just lastLine -> do
      let truncated = String.take char lastLine
      String.joinWith "\n" (prefix <> [ truncated ])
