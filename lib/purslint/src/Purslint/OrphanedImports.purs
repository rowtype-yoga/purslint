-- | Removing the imports that only the code a fix replaced needed, so `--fix` doesn't leave
-- | an unused import behind (`foldr` after `foldr (+) 0` became `sum`).
module Purslint.OrphanedImports (dropOrphanedImports) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isNothing)
import Data.String as String
import Data.Tuple (Tuple(..), snd)
import Purslint.Fix (replaceRange)
import Purslint.Layout (printNodeAsIs)
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Traversal (defaultMonoidalVisitor, foldMapModule)
import PureScript.CST.Types (Binder(..), DataMembers(..), Export(..), Expr(..), Ident(..), Import(..), ImportDecl(..), Module(..), ModuleHeader(..), Name(..), Operator(..), Proper(..), QualifiedName(..), Separated(..), Type(..), Wrapped(..))

-- | The fixed source without the import items the original used and the fixed code no
-- | longer does. Items that were unused before stay: they're the author's business.
dropOrphanedImports :: String -> String -> String
dropOrphanedImports original fixed = case parseModule original, parseModule fixed of
  ParseSucceeded before, ParseSucceeded after -> do
    let usedBefore = usedIn before
    let usedAfter = usedIn after
    let orphaned item = case itemNames item of
          Just names -> Array.any (\name -> Array.elem name usedBefore) names && not (Array.any (\name -> Array.elem name usedAfter) names)
          Nothing -> false
    foldl removeFrom fixed (Array.reverse (Array.mapMaybe (edit orphaned) (importsOf after)))
  _, _ -> fixed
  where
  removeFrom source { range, replacement } = replaceRange source range replacement

  importsOf (Module { header: ModuleHeader header }) = header.imports

  -- Only unaliased, explicit, single-line import lists are edited; every other import stays as is.
  edit orphaned decl@(ImportDecl { qualified, names: Just (Tuple hiding (Wrapped list@{ value: Separated { head, tail } })) })
    | isNothing qualified
    , isNothing hiding
    , (rangeOf decl).start.line == (rangeOf decl).end.line = do
        let items = Array.cons head (map snd tail)
        let kept = Array.filter (not <<< orphaned) items
        if Array.length kept == Array.length items then Nothing
        else if Array.null kept then Just { range: wholeLines (rangeOf decl), replacement: "" }
        else Just
          { range: { start: list.open.range.start, end: list.close.range.end }
          , replacement: "(" <> String.joinWith ", " (map (String.trim <<< printNodeAsIs) kept) <> ")"
          }
  edit _ _ = Nothing

  wholeLines range = { start: { line: range.start.line, column: 0 }, end: { line: range.end.line + 1, column: 0 } }

-- | The names an import item brings in, where purslint knows them all: a value, an
-- | operator, a type with the constructors it lists, or one of a few well-known types
-- | imported with `(..)`. Nothing for anything else, which then always stays.
itemNames :: Import Void -> Maybe (Array String)
itemNames = case _ of
  ImportValue (Name { name: Ident name }) -> Just [ name ]
  ImportOp (Name { name: Operator name }) -> Just [ "(" <> name <> ")" ]
  ImportType (Name { name: Proper name }) Nothing -> Just [ name ]
  ImportType (Name { name: Proper name }) (Just (DataEnumerated (Wrapped { value: Nothing }))) -> Just [ name ]
  ImportType (Name { name: Proper name }) (Just (DataEnumerated (Wrapped { value: Just (Separated { head, tail }) }))) ->
    Just (Array.cons name (map (\(Name { name: Proper constructor }) -> constructor) (Array.cons head (map snd tail))))
  ImportType (Name { name: Proper name }) (Just (DataAll _)) -> Array.cons name <$> knownConstructors name
  _ -> Nothing
  where
  knownConstructors = case _ of
    "Maybe" -> Just [ "Just", "Nothing" ]
    "Either" -> Just [ "Left", "Right" ]
    "Tuple" -> Just [ "Tuple" ]
    _ -> Nothing

-- | Every unqualified value, operator, constructor and type the module mentions outside its
-- | imports, the export list included.
usedIn :: Module Void -> Array String
usedIn m@(Module { header: ModuleHeader header }) = exported <> foldMapModule visitor (withoutImports m)
  where
  withoutImports (Module mod) = Module mod { header = ModuleHeader header { imports = [] } }

  exported = case header.exports of
    Just (Wrapped { value: Separated { head, tail } }) -> Array.mapMaybe exportName (Array.cons head (map snd tail))
    Nothing -> []

  exportName = case _ of
    ExportValue (Name { name: Ident name }) -> Just name
    ExportOp (Name { name: Operator name }) -> Just ("(" <> name <> ")")
    ExportType (Name { name: Proper name }) _ -> Just name
    _ -> Nothing

  visitor = defaultMonoidalVisitor
    { onExpr = case _ of
        ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> [ name ]
        ExprConstructor (QualifiedName { module: Nothing, name: Proper name }) -> [ name ]
        ExprOpName (QualifiedName { module: Nothing, name: Operator name }) -> [ "(" <> name <> ")" ]
        ExprOp _ operations -> Array.mapMaybe operatorName (map (\(Tuple operator _) -> operator) (Array.fromFoldable operations))
        _ -> []
    , onBinder = case _ of
        BinderOp _ operations -> Array.mapMaybe operatorName (map (\(Tuple operator _) -> operator) (Array.fromFoldable operations))
        BinderConstructor (QualifiedName { module: Nothing, name: Proper name }) _ -> [ name ]
        _ -> []
    , onType = case _ of
        TypeConstructor (QualifiedName { module: Nothing, name: Proper name }) -> [ name ]
        _ -> []
    }

  operatorName = case _ of
    QualifiedName { module: Nothing, name: Operator name } -> Just ("(" <> name <> ")")
    _ -> Nothing
