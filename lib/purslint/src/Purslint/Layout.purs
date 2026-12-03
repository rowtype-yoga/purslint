-- | Printing code back into a new place without breaking PureScript's layout rules.
module Purslint.Layout
  ( printAt
  , printNodeAt
  , isLine
  , isComment
  , commentCount
  , printArgument
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, sum)
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Data.String as String
import PureScript.CST.Print (printToken)
import PureScript.CST.Range (class TokensOf, tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Types (Comment(..), Expr(..), LineFeed(..), SourceToken)

-- | Prints a node with its first token at the given column; see `printAt`.
printNodeAt :: forall node. TokensOf node => Int -> node -> String
printNodeAt column = printAt column <<< TokenList.toArray <<< tokensOf

-- | Prints the tokens with the first one at the given column, after any comments that lead
-- | up to it. Every following line moves by the same amount, but at least far enough to stay
-- | right of that column, as layout needs.
printAt :: Int -> Array SourceToken -> String
printAt column tokens = String.trim case Array.uncons tokens of
  Nothing -> ""
  Just { head: first, tail: rest } ->
    foldMap (\comment -> comment <> "\n" <> power " " column) (commentsBefore first)
      <> printToken first.value
      <> foldMap printTrailing first.trailingComments
      <> foldMap (printShifted (shiftAfter first rest)) rest
  where
  commentsBefore token = token.leadingComments # Array.mapMaybe case _ of
    Comment text -> Just text
    _ -> Nothing

  shiftAfter first rest = do
    let towardsColumn = column - first.range.start.column
    let lineStarts = rest # Array.filter (Array.any isLine <<< _.leadingComments) # map _.range.start.column
    case Array.head (Array.sort lineStarts) of
      Nothing -> towardsColumn
      Just leftmost -> max towardsColumn (column + 2 - leftmost)

printShifted :: Int -> SourceToken -> String
printShifted shift token =
  foldMap printLeading token.leadingComments
    <> printToken token.value
    <> foldMap printTrailing token.trailingComments
  where
  printLeading = case _ of
    Comment text -> text
    Space n -> power " " (max 0 (n + shift))
    Line lineFeed n -> power (printLineFeed lineFeed) n

printTrailing :: Comment Void -> String
printTrailing = case _ of
  Comment text -> text
  Space n -> power " " n
  Line v _ -> absurd v

printLineFeed :: LineFeed -> String
printLineFeed = case _ of
  LF -> "\n"
  CRLF -> "\r\n"

isLine :: forall lineFeed. Comment lineFeed -> Boolean
isLine = case _ of
  Line _ _ -> true
  _ -> false

isComment :: forall lineFeed. Comment lineFeed -> Boolean
isComment = case _ of
  Comment _ -> true
  _ -> false

-- | How many comments sit among the node's tokens, not counting those before its first token.
commentCount :: forall node. TokensOf node => node -> Int
commentCount node = case Array.uncons (TokenList.toArray (tokensOf node)) of
  Nothing -> 0
  Just { head: first, tail: rest } -> trailingComments first + sum (map (\token -> leadingComments token + trailingComments token) rest)
  where
  leadingComments token = Array.length (Array.filter isComment token.leadingComments)
  trailingComments token = Array.length (Array.filter isComment token.trailingComments)

-- | An expression written as a function argument: as is when it is atomic, otherwise in
-- | parentheses, so that `f (g x)` doesn't become `f g x`.
printArgument :: Expr Void -> String
printArgument expr = if atomic then printNodeAt 0 expr else "(" <> printNodeAt 0 expr <> ")"
  where
  atomic = case expr of
    ExprIdent _ -> true
    ExprConstructor _ -> true
    ExprBoolean _ _ -> true
    ExprInt _ _ -> true
    ExprNumber _ _ -> true
    ExprString _ _ -> true
    ExprChar _ _ -> true
    ExprArray _ -> true
    ExprRecord _ -> true
    ExprParens _ -> true
    ExprRecordAccessor _ -> true
    _ -> false
