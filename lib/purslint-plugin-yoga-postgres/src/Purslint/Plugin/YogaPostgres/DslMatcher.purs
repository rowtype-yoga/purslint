module Purslint.Plugin.YogaPostgres.DslMatcher where

import Prelude
import Prim hiding (Type)

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapModule)
import PureScript.CST.Types (AppSpine(..), Expr(..), Ident(..), ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..), Operator(..), QualifiedName(..), Type(..))

data SqlContext
  = SelectList
  | Predicate
  | OrderByList
  | GroupByList
  | ColumnList
  | LimitOffset

type DslCall =
  { context :: SqlContext
  , fragment :: String
  , typeNode :: Type Void
  , functionName :: String
  }

hasYogaPostgresImport :: Module Void -> Boolean
hasYogaPostgresImport (Module { header: ModuleHeader header }) =
  Array.any isSchemaImport header.imports
  where
  isSchemaImport (ImportDecl imp) = case imp.module of
    Name { name: ModuleName n } ->
      n == "Yoga.Postgres.Schema" || n == "Yoga.Postgres"

extractDslCalls :: Module Void -> Array DslCall
extractDslCalls mod = foldMapModule visitor mod
  where
  visitor = defaultMonoidalVisitor { onExpr = checkExpr }

  checkExpr :: Expr Void -> Array DslCall
  checkExpr = case _ of
    ExprOp lhs ops -> do
      let rhsExprs = NEA.toArray ops
      let fromLhs = extractFromExpr lhs
      let fromRhs = rhsExprs # Array.concatMap \(Tuple (QualifiedName { name: Operator op }) rhs) ->
            if op == "#" then extractFromExpr rhs
            else []
      fromLhs <> fromRhs
    _ -> []

  extractFromExpr :: Expr Void -> Array DslCall
  extractFromExpr = case _ of
    ExprApp fn args -> extractFromApp fn (NEA.toArray args)
    _ -> []

  extractFromApp :: Expr Void -> Array (AppSpine Expr Void) -> Array DslCall
  extractFromApp fn args = case getFnName fn of
    Nothing -> []
    Just name -> do
      let typeArgs = args # Array.mapMaybe \spine -> case spine of
            AppType _ typ -> Just typ
            _ -> Nothing
      matchDslFunction name typeArgs

  getFnName :: Expr Void -> Maybe String
  getFnName = case _ of
    ExprIdent (QualifiedName { name: Ident n }) -> Just n
    _ -> Nothing

  matchDslFunction :: String -> Array (Type Void) -> Array DslCall
  matchDslFunction name typeArgs = case name of
    "select" -> firstArgAs SelectList name typeArgs
    "selectDistinct" -> firstArgAs SelectList name typeArgs
    "returning" -> firstArgAs SelectList name typeArgs
    "selectDistinctOn" -> case typeArgs of
      [ t1, t2 ] ->
        stringToCall ColumnList name t1 <>
        stringToCall SelectList name t2
      _ -> []
    "where_" -> firstArgAs Predicate name typeArgs
    "having" -> firstArgAs Predicate name typeArgs
    "innerJoin" -> firstArgAs Predicate name typeArgs
    "leftJoin" -> firstArgAs Predicate name typeArgs
    "innerJoinAs" -> case typeArgs of
      [ _, t2 ] -> stringToCall Predicate name t2
      _ -> []
    "leftJoinAs" -> case typeArgs of
      [ _, t2 ] -> stringToCall Predicate name t2
      _ -> []
    "orderBy" -> firstArgAs OrderByList name typeArgs
    "groupBy" -> firstArgAs GroupByList name typeArgs
    "limit" -> firstArgAs LimitOffset name typeArgs
    "offset" -> firstArgAs LimitOffset name typeArgs
    "onConflictDoNothing" -> firstArgAs ColumnList name typeArgs
    "onConflict" -> case typeArgs of
      [ t1, _ ] -> stringToCall ColumnList name t1
      _ -> []
    _ -> []

  firstArgAs :: SqlContext -> String -> Array (Type Void) -> Array DslCall
  firstArgAs ctx name typeArgs = case Array.head typeArgs of
    Just t -> stringToCall ctx name t
    Nothing -> []

  stringToCall :: SqlContext -> String -> Type Void -> Array DslCall
  stringToCall ctx name = case _ of
    t@(TypeString _ s) ->
      [ { context: ctx
        , fragment: s
        , typeNode: t
        , functionName: name
        }
      ]
    _ -> []
