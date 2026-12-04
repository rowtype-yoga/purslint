-- | Which local names code uses or binds, for rules that move or drop code and must not
-- | change what a name refers to. Both answers err on the side of too many names.
module Purslint.Variables
  ( variablesIn
  , boundBy
  , namesBoundIn
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapBinder, foldMapExpr, foldMapModule)
import PureScript.CST.Types (Binder(..), Declaration(..), Expr(..), Foreign(..), Ident(..), Labeled(..), Guarded(..), GuardedExpr(..), LetBinding(..), Module, Name(..), QualifiedName(..), RecordLabeled(..), Separated(..), Where(..), Wrapped(..))
import Data.Array.NonEmpty as NEA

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

-- | Every name the module defines or binds anywhere: its declarations, and all parameters,
-- | patterns and let or where bindings inside them.
namesBoundIn :: Module Void -> Array String
namesBoundIn = foldMapModule defaultMonoidalVisitor
  { onBinder = boundBy
  , onDecl = case _ of
      DeclValue binding@{ name: Name { name: Ident name } } -> Array.cons name (whereNames binding)
      DeclSignature (Labeled { label: Name { name: Ident name } }) -> [ name ]
      DeclForeign _ _ (ForeignValue (Labeled { label: Name { name: Ident name } })) -> [ name ]
      _ -> []
  , onExpr = case _ of
      ExprLet { bindings } -> Array.concatMap letNames (NEA.toArray bindings)
      _ -> []
  }
  where
  letNames = case _ of
    LetBindingName binding@{ name: Name { name: Ident name } } -> Array.cons name (whereNames binding)
    LetBindingSignature (Labeled { label: Name { name: Ident name } }) -> [ name ]
    _ -> []

  whereNames { guarded } = case guarded of
    Unconditional _ clause -> namesOfWhere clause
    Guarded guards -> Array.concatMap (\(GuardedExpr guard) -> namesOfWhere guard.where) (NEA.toArray guards)

  namesOfWhere (Where { bindings }) = case bindings of
    Just (Tuple _ letBindings) -> Array.concatMap letNames (NEA.toArray letBindings)
    Nothing -> []

pun :: forall a. RecordLabeled a -> Maybe String
pun = case _ of
  RecordPun (Name { name: Ident name }) -> Just name
  RecordField _ _ _ -> Nothing
