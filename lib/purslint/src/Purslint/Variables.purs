-- | Which local names code uses or binds, for rules that move or drop code and must not
-- | change what a name refers to. Both answers err on the side of too many names.
module Purslint.Variables
  ( variablesIn
  , boundBy
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapBinder, foldMapExpr)
import PureScript.CST.Types (Binder(..), Expr(..), Ident(..), Name(..), QualifiedName(..), RecordLabeled(..), Separated(..), Wrapped(..))

-- | Every unqualified name the expression mentions, record puns like `{ x }` included.
variablesIn :: Expr Void -> Array String
variablesIn = foldMapExpr defaultMonoidalVisitor
  { onExpr = case _ of
      ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> [ name ]
      ExprRecord (Wrapped { value: Just (Separated { head, tail }) }) -> Array.mapMaybe pun (Array.cons head (map (\(Tuple _ field) -> field) tail))
      _ -> []
  }

-- | Every name the pattern binds.
boundBy :: Binder Void -> Array String
boundBy = foldMapBinder defaultMonoidalVisitor
  { onBinder = case _ of
      BinderVar (Name { name: Ident name }) -> [ name ]
      BinderNamed (Name { name: Ident name }) _ _ -> [ name ]
      BinderRecord (Wrapped { value: Just (Separated { head, tail }) }) -> Array.mapMaybe pun (Array.cons head (map (\(Tuple _ field) -> field) tail))
      _ -> []
  }

pun :: forall a. RecordLabeled a -> Maybe String
pun = case _ of
  RecordPun (Name { name: Ident name }) -> Just name
  RecordField _ _ _ -> Nothing
