-- | Recognising the small pieces of syntax rules look for, through any parentheses.
module Purslint.Match
  ( unparen
  , isName
  , nameOf
  , applied
  , operation
  , isConstructor
  , isIntLiteral
  , isBooleanLiteral
  , lambdaOf
  , singleLine
  , notParenthesised
  ) where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (AppSpine(..), Binder(..), Expr(..), Ident(..), IntValue(..), Name(..), Operator(..), Proper(..), QualifiedName(..), Wrapped(..))

-- | The expression inside any parentheses.
unparen :: Expr Void -> Expr Void
unparen = case _ of
  ExprParens (Wrapped { value }) -> unparen value
  expr -> expr

-- | The unqualified name, as in `map`, not `Array.map`.
isName :: String -> Expr Void -> Boolean
isName name expr = nameOf expr == Just name

nameOf :: Expr Void -> Maybe String
nameOf expr = case unparen expr of
  ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> Just name
  _ -> Nothing

-- | The arguments the named function is applied to, when they are all plain terms.
applied :: String -> Expr Void -> Maybe (Array (Expr Void))
applied name expr = case unparen expr of
  ExprApp function args | isName name function -> traverse term (NEA.toArray args)
  _ -> Nothing
  where
  term = case _ of
    AppTerm value -> Just value
    AppType _ _ -> Nothing

-- | `left op right` with a single unqualified operator.
operation :: Expr Void -> Maybe { left :: Expr Void, operator :: String, right :: Expr Void }
operation expr = case unparen expr of
  ExprOp left operations
    | [ Tuple (QualifiedName { module: Nothing, name: Operator operator }) right ] <- NEA.toArray operations -> Just { left, operator, right }
  _ -> Nothing

isConstructor :: String -> Expr Void -> Boolean
isConstructor name expr = case unparen expr of
  ExprConstructor (QualifiedName { name: Proper constructor }) -> constructor == name
  _ -> false

isIntLiteral :: Int -> Expr Void -> Boolean
isIntLiteral value expr = case unparen expr of
  ExprInt _ (SmallInt literal) -> literal == value
  _ -> false

isBooleanLiteral :: Boolean -> Expr Void -> Boolean
isBooleanLiteral value expr = case unparen expr of
  ExprBoolean _ literal -> literal == value
  _ -> false

-- | The variable names and body of a lambda whose parameters are all plain variables.
lambdaOf :: Expr Void -> Maybe { parameters :: Array String, body :: Expr Void }
lambdaOf expr = case unparen expr of
  ExprLambda { binders, body } -> { parameters: _, body } <$> traverse variable (NEA.toArray binders)
  _ -> Nothing
  where
  variable = case _ of
    BinderVar (Name { name: Ident name }) -> Just name
    _ -> Nothing

singleLine :: Expr Void -> Boolean
singleLine expr = (rangeOf expr).start.line == (rangeOf expr).end.line

-- | Runs the check on every expression but a parenthesised one: the helpers above look
-- | through parentheses, so the expression inside gets checked on its own.
notParenthesised :: forall a. (Expr Void -> Array a) -> Expr Void -> Array a
notParenthesised check = case _ of
  ExprParens _ -> []
  expr -> check expr
