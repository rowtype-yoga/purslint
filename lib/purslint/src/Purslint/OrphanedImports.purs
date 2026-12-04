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
import PureScript.CST.Types (Binder(..), Export(..), Expr(..), Ident(..), Import(..), ImportDecl(..), Module(..), ModuleHeader(..), Name(..), Operator(..), QualifiedName(..), Separated(..), Wrapped(..))

-- | The fixed source without the import items the original used and the fixed code no
-- | longer does. Items that were unused before stay: they're the author's business.
dropOrphanedImports :: String -> String -> String
dropOrphanedImports original fixed = case parseModule original, parseModule fixed of
  ParseSucceeded before, ParseSucceeded after -> do
    let orphaned name = Array.elem name (usedIn before) && not (Array.elem name (usedIn after))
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
        let kept = Array.filter (not <<< orphaned <<< itemName) items
        if Array.length kept == Array.length items then Nothing
        else if Array.null kept then Just { range: wholeLines (rangeOf decl), replacement: "" }
        else Just
          { range: { start: list.open.range.start, end: list.close.range.end }
          , replacement: "(" <> String.joinWith ", " (map (String.trim <<< printNodeAsIs) kept) <> ")"
          }
  edit _ _ = Nothing

  wholeLines range = { start: { line: range.start.line, column: 0 }, end: { line: range.end.line + 1, column: 0 } }

-- | The name an import item brings in, for values and operators: the items a fix can orphan.
itemName :: Import Void -> String
itemName = case _ of
  ImportValue (Name { name: Ident name }) -> name
  ImportOp (Name { name: Operator name }) -> "(" <> name <> ")"
  _ -> ""

-- | Every unqualified value and operator the module mentions outside its imports, the
-- | export list included.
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
    _ -> Nothing

  visitor = defaultMonoidalVisitor
    { onExpr = case _ of
        ExprIdent (QualifiedName { module: Nothing, name: Ident name }) -> [ name ]
        ExprOpName (QualifiedName { module: Nothing, name: Operator name }) -> [ "(" <> name <> ")" ]
        ExprOp _ operations -> Array.mapMaybe operatorName (map (\(Tuple operator _) -> operator) (Array.fromFoldable operations))
        _ -> []
    , onBinder = case _ of
        BinderOp _ operations -> Array.mapMaybe operatorName (map (\(Tuple operator _) -> operator) (Array.fromFoldable operations))
        _ -> []
    }

  operatorName = case _ of
    QualifiedName { module: Nothing, name: Operator name } -> Just ("(" <> name <> ")")
    _ -> Nothing
