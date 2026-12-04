module Purslint.Print where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Foldable (foldl, foldMap)
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.Regex (regex, replace)
import Data.String.Regex.Flags (global)
import Data.Either (either)
import PureScript.CST.Print (printToken, printSourceToken)
import PureScript.CST.Range (tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Types (Binder, Expr, SourceToken, Token(..), Type)

-- | Print an expression back to source code with tidy-style formatting. One that spans
-- | several lines keeps its line breaks and indentation as written: joined onto one line, the
-- | statements of a `do` block or the branches of a `case` would run into each other and
-- | mean something else.
printExpr :: Expr Void -> String
printExpr expr = do
  let tokens = TokenList.toArray (tokensOf expr)
  if spansLines tokens then printAsWritten tokens else printTokens tokens

spansLines :: Array SourceToken -> Boolean
spansLines tokens = case Array.head tokens, Array.last tokens of
  Just first, Just last -> first.range.start.line /= last.range.end.line
  _, _ -> false

-- | The tokens with the whitespace between them as in the source, without the comments
-- | before the first token or after the last, which lie outside the expression.
printAsWritten :: Array SourceToken -> String
printAsWritten tokens = String.trim (foldMap printSourceToken (Array.mapWithIndex bare tokens))
  where
  lastIndex = Array.length tokens - 1
  bare index token = token
    { leadingComments = if index == 0 then [] else token.leadingComments
    , trailingComments = if index == lastIndex then [] else token.trailingComments
    }

-- | Print an expression preserving original whitespace/newlines
printExprMultiline :: Expr Void -> String
printExprMultiline expr = do
  let tokens = TokenList.toArray (tokensOf expr)
  String.trim $ foldMap printSourceToken tokens

-- | Print an expression without comments with tidy-style formatting
printExprNoComments :: Expr Void -> String
printExprNoComments = printExpr

-- | Print a binder back to source code with tidy-style formatting
printBinder :: Binder Void -> String
printBinder binder = do
  let tokens = TokenList.toArray (tokensOf binder)
  printTokens tokens

-- | Print a type back to source code with tidy-style formatting
printType :: Type Void -> String
printType typ = do
  let tokens = TokenList.toArray (tokensOf typ)
  printTokens tokens

-- | Print tokens with tidy-style spacing. Inside braces a `:` labels a record field and
-- | sits right after the label: `{ size: 1 }`.
printTokens :: Array SourceToken -> String
printTokens tokens = String.trim (foldl go { prev: Nothing, braces: 0, result: "" } tokens).result
  where
  go acc tok = do
    let t = tok.value
    let space = if acc.braces > 0 && isColon t then "" else needsSpaceBetween acc.prev t
    { prev: Just t, braces: acc.braces + braceChange t, result: acc.result <> space <> printToken t }

  isColon = case _ of
    TokOperator Nothing ":" -> true
    _ -> false

  braceChange = case _ of
    TokLeftBrace -> 1
    TokRightBrace -> -1
    _ -> 0

-- | Determine spacing between two tokens (tidy-style)
needsSpaceBetween :: Maybe Token -> Token -> String
needsSpaceBetween prev curr = case prev of
  Nothing -> ""
  Just p ->
    -- Nothing between empty brackets: [], {}
    if emptyPair p curr then ""
    -- Space after opening brackets: [ x, { a:
    else if needsSpaceAfter p then " "
    -- Space before closing brackets: x ], a }
    else if needsSpaceBefore curr then " "
    -- No space after certain tokens
    else if noSpaceAfter p then ""
    -- No space before certain tokens
    else if noSpaceBefore curr then ""
    -- Default: space between tokens
    else " "

emptyPair :: Token -> Token -> Boolean
emptyPair = case _, _ of
  TokLeftSquare, TokRightSquare -> true
  TokLeftBrace, TokRightBrace -> true
  _, _ -> false

-- | Tokens that need space after them (tidy-style)
needsSpaceAfter :: Token -> Boolean
needsSpaceAfter = case _ of
  TokLeftSquare -> true   -- [ x
  TokLeftBrace -> true    -- { a
  _ -> false

-- | Tokens that need space before them (tidy-style)
needsSpaceBefore :: Token -> Boolean
needsSpaceBefore = case _ of
  TokRightSquare -> true  -- x ]
  TokRightBrace -> true   -- a }
  _ -> false

-- | Tokens that should NOT have space after them
noSpaceAfter :: Token -> Boolean
noSpaceAfter = case _ of
  TokBackslash -> true    -- \x
  TokLeftParen -> true    -- (x
  TokDot -> true          -- a.b
  TokAt -> true           -- @x
  TokPipe -> true         -- |x in guards
  _ -> false

-- | Tokens that should NOT have space before them
noSpaceBefore :: Token -> Boolean
noSpaceBefore = case _ of
  TokRightParen -> true   -- x)
  TokComma -> true        -- x,
  TokDot -> true          -- a.b
  _ -> false

-- | Collapse multiple spaces into single space and trim
normalizeWhitespace :: String -> String
normalizeWhitespace s = do
  let
    collapsed = either (const s) (\r -> replace r " " s) (regex "\\s+" global)
  String.trim collapsed
