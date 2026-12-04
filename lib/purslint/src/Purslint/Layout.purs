-- | Printing code back into a new place without breaking PureScript's layout rules.
module Purslint.Layout
  ( printAt
  , printNodeAt
  , printNodeInPlaceAt
  , printNodeAsIs
  , isLine
  , isComment
  , commentCount
  , printArgument
  , printOperand
  , printed
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap, sum)
import Data.Maybe (Maybe(..))
import Data.Monoid (power)
import Data.String as String
import PureScript.CST.Print (printToken)
import Purslint.Print (printExpr)
import PureScript.CST.Range (class TokensOf, rangeOf, tokensOf)
import PureScript.CST.Range.TokenList as TokenList
import PureScript.CST.Types (Comment(..), Expr(..), LineFeed(..), SourceToken)

-- | Prints a node with its first token at the given column, keeping its shape: following
-- | lines move along with the first, unless some started left of it. Only for code that
-- | doesn't open a layout block of its own at that column, such as a function argument.
printNodeInPlaceAt :: forall node. TokensOf node => Int -> node -> String
printNodeInPlaceAt column node = case Array.uncons tokens of
  Just { head: first, tail: rest }
    | Array.all (\token -> token.range.start.column >= first.range.start.column) (lineStarts rest) ->
        String.trim (foldMap (printShifted (column - first.range.start.column)) tokens)
  _ -> printAt column tokens
  where
  tokens = withinRange (TokenList.toArray (tokensOf node))
  lineStarts = Array.filter (Array.any isLine <<< _.leadingComments)

-- | Prints a node exactly as it stands, every line where it was: for taking away what
-- | surrounds it without touching its layout.
printNodeAsIs :: forall node. TokensOf node => node -> String
printNodeAsIs node = String.trim (foldMap (printShifted 0) (withinRange (TokenList.toArray (tokensOf node))))

-- | Prints a node with its first token at the given column; see `printAt`.
printNodeAt :: forall node. TokensOf node => Int -> node -> String
printNodeAt column = printAt column <<< TokenList.toArray <<< tokensOf

-- | Prints the tokens with the first one at the given column, after any comments that lead
-- | up to it. Every following line moves by the same amount, but at least far enough to stay
-- | right of that column, as layout needs.
printAt :: Int -> Array SourceToken -> String
printAt column allTokens = String.trim case Array.uncons tokens of
  Nothing -> ""
  Just { head: first, tail: rest } ->
    foldMap (\comment -> comment <> "\n" <> power " " column) (commentsBefore first)
      <> printToken first.value
      <> foldMap printTrailing first.trailingComments
      <> foldMap (printShifted (shiftAfter first rest)) rest
  where
  tokens = withinRange allTokens
  commentsBefore token = token.leadingComments # Array.mapMaybe case _ of
    Comment text -> Just text
    _ -> Nothing

  shiftAfter first rest = do
    let towardsColumn = column - first.range.start.column
    let lineStarts = rest # Array.filter (Array.any isLine <<< _.leadingComments) # map _.range.start.column
    case Array.head (Array.sort lineStarts) of
      Nothing -> towardsColumn
      Just leftmost -> max towardsColumn (column + 2 - leftmost)

-- | A comment after the last token lies outside the node's range, so a fix that replaces
-- | the range leaves it where it is; printing it too would duplicate it.
withinRange :: Array SourceToken -> Array SourceToken
withinRange tokens = case Array.unsnoc tokens of
  Just { init, last } -> Array.snoc init last { trailingComments = [] }
  Nothing -> tokens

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
printArgument expr = if atomic then printed expr else "(" <> printed expr <> ")"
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

-- | An expression written as an operand of an operator: in parentheses when it binds more
-- | loosely than an application, as another operator expression or a lambda does.
printOperand :: Expr Void -> String
printOperand expr = if loose then "(" <> printed expr <> ")" else printed expr
  where
  loose = case expr of
    ExprOp _ _ -> true
    ExprInfix _ _ -> true
    ExprNegate _ _ -> true
    ExprTyped _ _ _ -> true
    ExprLambda _ -> true
    ExprIf _ -> true
    ExprCase _ -> true
    ExprLet _ -> true
    ExprDo _ -> true
    ExprAdo _ -> true
    _ -> false

-- | Single-line code in purslint's usual spacing; multi-line code as written, every later
-- | line where it was: those columns were right for the context the code stands in, and
-- | moving them left could carry them out of it.
printed :: Expr Void -> String
printed expr
  | (rangeOf expr).start.line == (rangeOf expr).end.line = printExpr expr
  | otherwise = printNodeAsIs expr
