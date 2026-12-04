-- | When an expression needs parentheses where it stands: decided from how tightly it binds
-- | and from the tokens either side of it. RedundantParens asks this to take parentheses
-- | away, and every fix asks it before putting a replacement in place.
module Purslint.Precedence
  ( Shape(..)
  , shapeOf
  , needsParens
  , Surroundings
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), maybe)
import PureScript.CST.Types (Expr(..), SourceRange, SourceToken, Token(..))

-- | How tightly an expression holds together.
data Shape
  = Atom
  | Application
  | Block
  | Operation

derive instance Eq Shape

shapeOf :: Expr Void -> Shape
shapeOf = case _ of
  ExprApp _ _ -> Application
  ExprRecordUpdate _ _ -> Application
  ExprLambda _ -> Block
  ExprCase _ -> Block
  ExprIf _ -> Block
  ExprLet _ -> Block
  ExprDo _ -> Block
  ExprAdo _ -> Block
  ExprOp _ _ -> Operation
  ExprInfix _ _ -> Operation
  ExprNegate _ _ -> Operation
  ExprTyped _ _ _ -> Operation
  _ -> Atom

-- | Whether code of that shape needs parentheses over the range, between those tokens:
-- | - an atom never does;
-- | - an application does where it is an argument, or something is applied to it;
-- | - a lambda, case, if, let, do or ado may end a call (`f 1 case _ of …`), but nothing
-- |   may follow it;
-- | - anything else needs delimiters on both sides.
-- | A token on a later line starts something new when it sits left of where the range's
-- | first line starts, or right below that start when the range doesn't begin its line
-- | (the next statement after `x <- (f y)`). Right below a range that begins its line, it
-- | is the next argument of the same call.
needsParens :: Surroundings -> SourceRange -> Shape -> Boolean
needsParens { before, after, lineStart } range = case _ of
  Atom -> false
  Application -> isArgument || maybe false continues after
  Block -> not (closedAfter && (isArgument || openedBefore))
  Operation -> not (openedBefore && closedAfter)
  where
  isArgument = maybe false (endsExpression <<< _.value) before
  openedBefore = maybe true (opens <<< _.value) before
  startsSomethingNew token = token.range.start.line > range.end.line && not (continuesFromBefore token.value) && case compare token.range.start.column lineStart of
    LT -> true
    EQ -> lineStart /= range.start.column
    GT -> false
  continues token = not (startsSomethingNew token) && continuesExpression token.value
  closedAfter = case after of
    Nothing -> true
    Just token -> startsSomethingNew token || closes token.value

-- | Operators and backticks never begin a statement: on a later line they continue the
-- | expression before them.
continuesFromBefore :: Token -> Boolean
continuesFromBefore = case _ of
  TokOperator _ _ -> true
  TokTick -> true
  TokDot -> true
  _ -> false

-- | The tokens either side of a range, and the column the range's first line starts at.
type Surroundings = { before :: Maybe SourceToken, after :: Maybe SourceToken, lineStart :: Int }

-- A token after which an argument would bind to what came before.
endsExpression :: Token -> Boolean
endsExpression = case _ of
  TokLowerName _ name -> not (Array.elem name keywords)
  TokUpperName _ _ -> true
  TokSymbolName _ _ -> true
  TokRightParen -> true
  TokRightSquare -> true
  TokRightBrace -> true
  TokString _ _ -> true
  TokRawString _ -> true
  TokChar _ _ -> true
  TokInt _ _ -> true
  TokNumber _ _ -> true
  TokHole _ -> true
  TokUnderscore -> true
  _ -> false

-- A token that, following an expression, is applied to it or selects from it: one that
-- starts an argument, a field access, or a type application.
continuesExpression :: Token -> Boolean
continuesExpression = case _ of
  TokLowerName _ name -> not (Array.elem name keywords) || Array.elem name [ "case", "if", "do", "ado", "let" ]
  TokUpperName _ _ -> true
  TokSymbolName _ _ -> true
  TokString _ _ -> true
  TokRawString _ -> true
  TokChar _ _ -> true
  TokInt _ _ -> true
  TokNumber _ _ -> true
  TokHole _ -> true
  TokUnderscore -> true
  TokLeftParen -> true
  TokLeftSquare -> true
  TokLeftBrace -> true
  TokBackslash -> true
  TokDot -> true
  TokAt -> true
  _ -> false

opens :: Token -> Boolean
opens = case _ of
  TokEquals -> true
  TokRightArrow _ -> true
  TokLeftArrow _ -> true
  TokDoubleColon _ -> true
  TokLeftParen -> true
  TokLeftSquare -> true
  TokComma -> true
  TokPipe -> true
  TokDot -> true
  TokLowerName Nothing keyword -> Array.elem keyword [ "then", "else", "of", "in", "if", "case", "do", "ado" ]
  _ -> false

closes :: Token -> Boolean
closes = case _ of
  TokRightParen -> true
  TokRightSquare -> true
  TokRightBrace -> true
  TokComma -> true
  TokPipe -> true
  TokRightArrow _ -> true
  TokLeftArrow _ -> true
  TokEquals -> true
  TokDoubleColon _ -> true
  TokLowerName Nothing keyword -> Array.elem keyword [ "then", "else", "of", "in", "where" ]
  _ -> false

keywords :: Array String
keywords = [ "in", "then", "else", "of", "do", "ado", "let", "if", "case", "where", "forall", "as", "hiding", "infix", "infixl", "infixr" ]
