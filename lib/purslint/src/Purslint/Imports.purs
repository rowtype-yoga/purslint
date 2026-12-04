module Purslint.Imports where

import Prelude

import Data.Array as Array
import Data.Foldable (foldr)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..), snd)
import PureScript.CST.Types (DataMembers(..), DelimitedNonEmpty, Ident(..), Import(..), ImportDecl(..), Module(..), ModuleHeader(..), ModuleName(..), Name(..), Operator(..), Proper(..), Separated(..), Wrapped(..))

-- | Information about what's imported from which module
type ImportInfo =
  { -- Values imported (unqualified) from Prelude-like modules
    preludeValues :: Set String
    -- Operators imported (unqualified) from Prelude-like modules
  , preludeOps :: Set String
    -- Whether Prelude is imported (open or with specific imports)
  , hasPrelude :: Boolean
    -- Which module each value imported by name, unqualified, comes from, from any module
  , origins :: Array { name :: String, moduleName :: String }
  }

-- | Check if a module is prelude-like (for debugging)
isPreludeModule :: String -> Boolean
isPreludeModule name = Set.member name preludeModules

-- | Modules considered "Prelude-like" for our purposes
preludeModules :: Set String
preludeModules = Set.fromFoldable
  [ "Prelude"
  , "Data.Functor"
  , "Data.Foldable"
  , "Data.Traversable"
  , "Control.Applicative"
  , "Control.Monad"
  , "Control.Bind"
  , "Control.Alternative"
  , "Data.Function"
  , "Data.Eq"
  , "Data.Boolean"
  , "Data.Maybe"
  , "Data.Tuple"
  , "Data.Monoid"
  , "Data.Semigroup"
  , "Data.Ord"
  , "Data.Array"
  , "Data.Either"
  , "Data.Bifunctor"
  , "Data.List"
  , "Data.List.Lazy"
  , "Control.Plus"
  , "Control.Alt"
  ]

-- | Standard Prelude values we care about
standardValues :: Set String
standardValues = Set.fromFoldable
  [ "map", "identity", "id", "not"
  , "traverse", "traverse_", "sequenceA", "sequence", "for", "for_"
  , "concat", "concatMap", "bind", "pure", "join"
  , "when", "unless"
  , "or", "and", "any", "all"
  , "length", "null", "head", "last", "take", "reverse", "sort"
  , "const", "void"
  , "maybe", "fromMaybe", "isJust", "isNothing", "Nothing", "Just"
  , "flip", "elem", "notElem", "elemIndex", "findIndex"
  , "mempty", "fold", "foldMap", "foldr", "foldl"
  , "fst", "snd", "uncurry"
  , "max", "min", "minimum", "maximum"
  , "compare", "comparing", "on"
  , "guard", "empty"
  , "catMaybes", "mapMaybe", "findMap"
  , "either", "Left", "Right"
  , "bimap", "first", "second"
  , "span", "break"
  , "negate"
  , "zip", "zipWith"
  , "repeat", "replicate"
  ]

-- | The standard values each Prelude-like module exports: an open import of `Prelude`
-- | brings in `map` but not `catMaybes`. Kept to what the rules ask about, and rather too
-- | few than too many: a name missing here only makes a rule hold back.
exportedValues :: String -> Array String
exportedValues = case _ of
  "Prelude" -> [ "map", "identity", "not", "bind", "pure", "join", "when", "unless", "const", "void", "flip", "mempty", "max", "min", "compare", "comparing", "negate" ]
  "Data.Functor" -> [ "map", "void" ]
  "Data.Foldable" -> [ "traverse_", "for_", "or", "and", "any", "all", "length", "null", "elem", "notElem", "fold", "foldMap", "foldr", "foldl", "minimum", "maximum", "findMap" ]
  "Data.Traversable" -> [ "traverse", "sequence", "sequenceA", "for" ]
  "Control.Applicative" -> [ "pure", "when", "unless" ]
  "Control.Monad" -> [ "join", "when", "unless", "bind", "pure" ]
  "Control.Bind" -> [ "bind", "join" ]
  "Control.Alternative" -> [ "guard", "empty" ]
  "Control.Plus" -> [ "empty" ]
  "Data.Function" -> [ "flip", "const", "on" ]
  "Data.Eq" -> []
  "Data.Boolean" -> []
  "Data.Maybe" -> [ "maybe", "fromMaybe", "isJust", "isNothing", "Just", "Nothing" ]
  "Data.Tuple" -> [ "fst", "snd", "uncurry" ]
  "Data.Monoid" -> [ "mempty" ]
  "Data.Semigroup" -> []
  "Data.Ord" -> [ "compare", "comparing", "min", "max" ]
  "Data.Array" -> [ "concat", "concatMap", "length", "null", "head", "last", "take", "reverse", "sort", "elem", "notElem", "elemIndex", "findIndex", "catMaybes", "mapMaybe", "findMap", "span", "zip", "zipWith", "replicate", "any", "all", "foldl", "foldr", "foldMap", "fold" ]
  "Data.Either" -> [ "either", "Left", "Right" ]
  "Data.Bifunctor" -> [ "bimap" ]
  "Data.List.Lazy" -> [ "repeat", "take", "replicate", "length", "null", "head", "last", "reverse", "concat", "concatMap", "catMaybes", "mapMaybe", "zip", "zipWith" ]
  "Data.List" -> [ "concat", "concatMap", "length", "null", "head", "last", "take", "reverse", "sort", "elem", "notElem", "elemIndex", "findIndex", "catMaybes", "mapMaybe", "span", "zip", "zipWith", "replicate" ]
  _ -> []

exportedOps :: String -> Array String
exportedOps = case _ of
  "Prelude" -> [ "<$>", "<#>", "<*>", ">>=", "=<<", "*>", "<<<", ">>>", "==", "/=", "<>", ">", ">=", "<", "<=", "$>", "&&", "||" ]
  "Data.Functor" -> [ "<$>", "<#>", "$>" ]
  "Control.Applicative" -> [ "<*>", "*>" ]
  "Control.Bind" -> [ ">>=", "=<<" ]
  "Control.Monad" -> [ ">>=", "=<<" ]
  "Control.Alternative" -> [ "<|>" ]
  "Control.Alt" -> [ "<|>" ]
  "Data.Eq" -> [ "==", "/=" ]
  "Data.Semigroup" -> [ "<>" ]
  "Data.Ord" -> [ ">", ">=", "<", "<=" ]
  "Data.Array" -> [ "!!" ]
  "Data.List.Lazy" -> [ "!!" ]
  "Data.List" -> [ "!!" ]
  _ -> []

-- | Standard Prelude operators we care about
standardOps :: Set String  
standardOps = Set.fromFoldable
  [ "<$>", "<#>", "<*>", ">>=", "=<<", ">>", "*>", "<<<", ">>>", "==", "/="
  , "<>", ">", ">=", "<", "<=", "$>", "!!", "<|>", "&&", "||"
  ]

-- | Extract import information from a module
getImportInfo :: Module Void -> ImportInfo
getImportInfo (Module { header: ModuleHeader header }) =
  let
    imports = header.imports
    results = map analyzeImport imports
  in foldr mergeInfo emptyInfo results

-- | Merge two ImportInfo records
mergeInfo :: ImportInfo -> ImportInfo -> ImportInfo
mergeInfo a b =
  { preludeValues: Set.union a.preludeValues b.preludeValues
  , preludeOps: Set.union a.preludeOps b.preludeOps
  , hasPrelude: a.hasPrelude || b.hasPrelude
  , origins: a.origins <> b.origins
  }

-- | Analyze a single import declaration
analyzeImport :: ImportDecl Void -> ImportInfo
analyzeImport decl = (preludeInfo decl) { origins = originsOf decl }

-- | The values an unqualified import names, with the module they come from.
originsOf :: ImportDecl Void -> Array { name :: String, moduleName :: String }
originsOf (ImportDecl imp) = case imp.qualified, imp.names of
  Nothing, Just (Tuple Nothing delimited) ->
    getDelimitedItems delimited # Array.mapMaybe getImportValue # map { name: _, moduleName }
  _, _ -> []
  where
  moduleName = case imp.module of
    Name { name: ModuleName n } -> n

-- | Where the value with this name was imported from, when it was imported by name.
originOf :: ImportInfo -> String -> Maybe String
originOf info name = _.moduleName <$> Array.find (\o -> o.name == name) info.origins

preludeInfo :: ImportDecl Void -> ImportInfo
preludeInfo (ImportDecl imp) =
  let
    moduleName = case imp.module of
      Name { name: ModuleName n } -> n
    isPreludeLike = Set.member moduleName preludeModules
    isQualified = case imp.qualified of
      Just _ -> true
      Nothing -> false
  in
    if not isPreludeLike || isQualified then
      -- Not a Prelude-like module or it's qualified - ignore
      emptyInfo
    else case imp.names of
      -- Open import: import Prelude, which brings in what that module exports
      Nothing ->
        { preludeValues: Set.fromFoldable (exportedValues moduleName)
        , preludeOps: Set.fromFoldable (exportedOps moduleName)
        , hasPrelude: moduleName == "Prelude"
        , origins: []
        }
      -- Selective import: import Prelude (map, (<$>))
      Just (Tuple hiding delimited) ->
        case hiding of
          -- Hiding import - assume everything it exports except the hidden is available
          Just _ ->
            { preludeValues: Set.fromFoldable (exportedValues moduleName)
            , preludeOps: Set.fromFoldable (exportedOps moduleName)
            , hasPrelude: moduleName == "Prelude"
            , origins: []
            }
          -- Explicit imports
          Nothing ->
            let
              imps = getDelimitedItems delimited
              vals = Array.mapMaybe getImportValue imps <> Array.concatMap constructorsOf imps
              ops = Array.mapMaybe getImportOp imps
            in
              { preludeValues: Set.fromFoldable vals
              , preludeOps: Set.fromFoldable ops
              , hasPrelude: moduleName == "Prelude"
              , origins: []
              }

emptyInfo :: ImportInfo
emptyInfo =
  { preludeValues: Set.empty
  , preludeOps: Set.empty
  , hasPrelude: false
  , origins: []
  }

-- | Extract items from a DelimitedNonEmpty
getDelimitedItems :: forall a. DelimitedNonEmpty a -> Array a
getDelimitedItems (Wrapped { value: Separated { head, tail } }) =
  Array.cons head (map snd tail)

-- | Get value name from Import if it's a value import
getImportValue :: Import Void -> Maybe String
getImportValue (ImportValue (Name { name: Ident n })) = Just n
getImportValue _ = Nothing

-- | The data constructors a type import brings in: those it lists, or for `(..)` those of
-- | the well-known types rules care about.
constructorsOf :: Import Void -> Array String
constructorsOf = case _ of
  ImportType (Name { name: Proper typeName }) (Just members) -> case members of
    DataAll _ -> knownConstructors typeName
    DataEnumerated (Wrapped { value: Just listed }) -> map (\(Name { name: Proper ctor }) -> ctor) (getSeparatedItems listed)
    DataEnumerated _ -> []
  _ -> []
  where
  knownConstructors = case _ of
    "Maybe" -> [ "Just", "Nothing" ]
    "Either" -> [ "Left", "Right" ]
    "Tuple" -> [ "Tuple" ]
    _ -> []
  getSeparatedItems (Separated { head, tail }) = Array.cons head (map snd tail)

-- | Get operator name from Import if it's an operator import
getImportOp :: Import Void -> Maybe String
getImportOp (ImportOp (Name { name: Operator n })) = Just n
getImportOp _ = Nothing

-- | Check if a value is available (imported from Prelude-like module)
hasValue :: ImportInfo -> String -> Boolean
hasValue info name = Set.member name info.preludeValues

-- | Check if an operator is available (imported from Prelude-like module)
hasOp :: ImportInfo -> String -> Boolean
hasOp info op = Set.member op info.preludeOps
