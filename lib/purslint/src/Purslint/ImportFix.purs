-- | Adding the imports a fix needs, after the fixes themselves are applied.
module Purslint.ImportFix (addMissingImports, importInsertion) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldMap, foldl)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String as String
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..), snd)
import Purslint.Types (RequiredImport)
import PureScript.CST (RecoveredParserResult(..), parseModule)
import PureScript.CST.Range (rangeOf)
import PureScript.CST.Types (Ident(..), Import(..), ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..), Operator(..), Proper(..), Separated(..), Wrapped(..))

-- | Adds an import for every required item the module can't see yet: one line per module,
-- | after the last import. An item counts as visible when its module is imported openly or
-- | with that item, or when any import already brings in a name like it.
addMissingImports :: Array RequiredImport -> String -> String
addMissingImports required source = do
  let merged = extendImportLists required source
  case importInsertion required merged of
    Just { afterLine, lines } -> insertAfter afterLine lines merged
    Nothing -> merged

-- | Missing items whose module the source already imports with a one-line list, unaliased,
-- | join that list: `import Data.Array (filter)` becomes `import Data.Array (filter, head)`
-- | instead of a second import of the same module, which the compiler warns about.
extendImportLists :: Array RequiredImport -> String -> String
extendImportLists required source = case parseModule source of
  ParseSucceeded (Module { header: ModuleHeader header }) -> do
    let missing = Array.nub (Array.filter (not <<< visible header.imports) required)
    let edits = Array.mapMaybe (extension missing) header.imports
    foldl (\text edit -> insertAt edit.at edit.text text) source (Array.reverse edits)
  _ -> source
  where
  extension missing (ImportDecl decl@{ names: Just (Tuple Nothing (Wrapped { value: Separated { head, tail } })) })
    | Nothing <- decl.qualified
    , (rangeOf (ImportDecl decl)).start.line == (rangeOf (ImportDecl decl)).end.line = do
        let Name { name: ModuleName moduleName } = decl.module
        let items = Array.mapMaybe _.importItem (Array.filter (\r -> r.moduleName == moduleName && isNothing r.qualifier) missing)
        let lastItem = fromMaybe head (map snd (Array.last tail))
        if Array.null items then Nothing
        else Just { at: (rangeOf lastItem).end, text: foldMap (", " <> _) (Array.nub items) }
  extension _ _ = Nothing

insertAt :: { line :: Int, column :: Int } -> String -> String -> String
insertAt { line, column } text source = do
  let lines = String.split (String.Pattern "\n") source
  case Array.index lines line of
    Just current -> String.joinWith "\n" (fromMaybe lines (Array.updateAt line (SCU.take column current <> text <> SCU.drop column current) lines))
    Nothing -> source

-- | The import lines `addMissingImports` would add, and the line they go after: what an
-- | editor needs to send the imports as an edit of their own.
importInsertion :: Array RequiredImport -> String -> Maybe { afterLine :: Int, lines :: Array String }
importInsertion required source = case parseModule source of
  ParseSucceeded (Module { header: ModuleHeader header }) -> do
    let missing = Array.nub (Array.filter (not <<< visible header.imports) required)
    if Array.null missing then Nothing
    else Just { afterLine: lastImportLine header, lines: importLines missing }
  _ -> Nothing
  where
  lastImportLine header = case Array.last header.imports of
    Just decl -> (rangeOf decl).end.line
    Nothing -> header.where.range.end.line

insertAfter :: Int -> Array String -> String -> String
insertAfter line newLines source = do
  let lines = String.split (String.Pattern "\n") source
  String.joinWith "\n" (Array.take (line + 1) lines <> newLines <> Array.drop (line + 1) lines)

importLines :: Array RequiredImport -> Array String
importLines missing = Array.groupAllBy (comparing key) missing # map line
  where
  key required = Tuple required.moduleName required.qualifier
  line group = case (NEA.head group).qualifier of
    Just qualifier -> "import " <> (NEA.head group).moduleName <> " as " <> qualifier
    Nothing -> "import " <> (NEA.head group).moduleName <> " (" <> String.joinWith ", " (Array.mapMaybe _.importItem (NEA.toArray group)) <> ")"

visible :: Array (ImportDecl Void) -> RequiredImport -> Boolean
visible imports required = Array.any covers imports
  where
  covers (ImportDecl decl) = do
    let Name { name: ModuleName moduleName } = decl.module
    let qualifier = decl.qualified <#> \(Tuple _ (Name { name: ModuleName q })) -> q
    case required.qualifier of
      Just wanted -> moduleName == required.moduleName && qualifier == Just wanted
      Nothing
        | Just _ <- qualifier -> false
        | otherwise -> case decl.names of
            Nothing -> moduleName == required.moduleName || Array.elem moduleName (alsoExportedBy required.importItem)
            Just (Tuple hiding (Wrapped { value: Separated { head, tail } })) -> do
              let names = map itemName (Array.cons head (map snd tail))
              if isNothing hiding then Array.any (\name -> Just name == required.importItem) names
              else moduleName == required.moduleName && not (Array.any (\name -> Just name == required.importItem) names)

itemName :: Import Void -> String
itemName = case _ of
  ImportValue (Name { name: Ident name }) -> name
  ImportOp (Name { name: Operator name }) -> "(" <> name <> ")"
  ImportType (Name { name: Proper name }) _ -> name
  ImportTypeOp _ (Name { name: Operator name }) -> "type (" <> name <> ")"
  ImportClass _ (Name { name: Proper name }) -> "class " <> name
  ImportError error -> absurd error

-- | Modules besides the one a fix names that export the item too, so that opening any of
-- | them already brings it into scope (and importing it again would clash).
alsoExportedBy :: Maybe String -> Array String
alsoExportedBy = case _ of
  Just item
    | Array.elem item [ "fold", "foldMap", "foldl", "foldr", "elem", "notElem", "any", "all", "find", "length", "null", "intercalate" ] -> [ "Data.Foldable", "Data.Array" ]
    | Array.elem item [ "catMaybes", "mapMaybe", "elemIndex", "findIndex", "head", "last" ] -> [ "Data.Array", "Data.List" ]
    | Array.elem item [ "findMap", "replicate" ] -> [ "Data.Array" ]
    | Array.elem item [ "minimum", "maximum", "and", "or", "traverse_", "for_", "sequence_" ] -> [ "Data.Foldable" ]
    | Array.elem item [ "traverse", "sequence", "for" ] -> [ "Data.Traversable" ]
    | Array.elem item [ "isJust", "isNothing", "fromMaybe", "maybe" ] -> [ "Data.Maybe" ]
    | Array.elem item [ "fst", "snd", "uncurry", "curry", "swap" ] -> [ "Data.Tuple" ]
  _ -> []
