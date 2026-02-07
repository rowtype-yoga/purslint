# Import Addition: Quick Start Roadmap

## Overview

This is a simplified roadmap to implement import addition in purslint. Start with MVP, then iterate.

---

## MVP: Level 1 (Start Here - 2-3 hours)

**Goal**: Add new import lines when module isn't imported yet. No merging.

### Step 1: Basic Parsing (30 min)

Add to `ImportFix.purs`:

```purescript
import PureScript.CST (parseModule, RecoveredParserResult(..))
import PureScript.CST.Types (Module(..), ModuleHeader(..), ImportDecl(..))
import Data.Array as Array

-- Parse source and get import declarations
getExistingImports :: String -> Either String (Array ImportDecl Void)
getExistingImports source =
  case parseModule source of
    ParseSucceeded mod -> Right $ extractImports mod
    ParseSucceededWithErrors mod _ -> Right $ extractImports mod
    ParseFailed _ -> Left "Parse failed"
  where
  extractImports (Module { header: ModuleHeader h }) = h.imports
```

### Step 2: Check If Module Imported (15 min)

```purescript
-- Check if a module is already imported
moduleAlreadyImported :: Array ImportDecl Void -> String -> Boolean
moduleAlreadyImported imports moduleName =
  Array.any (matchesModule moduleName) imports
  where
  matchesModule :: String -> ImportDecl Void -> Boolean
  matchesModule name (ImportDecl { module: Name { name: ModuleName n } }) = 
    n == name
```

### Step 3: Find Insert Position (30 min)

```purescript
-- Find line number where to insert new import (after last import)
findImportInsertLine :: String -> Int
findImportInsertLine source =
  let lines = String.split (String.Pattern "\n") source
      importLineIndices = Array.mapWithIndex (\i line -> { i, line }) lines
                        # Array.filter (\{ line } -> startsWithImport line)
                        # map _.i
  in case Array.last importLineIndices of
       Just lastImportIdx -> lastImportIdx + 1
       Nothing -> findModuleHeaderEnd source
  where
  startsWithImport line = 
    let trimmed = String.trim line
    in String.take 6 trimmed == "import"
  
  -- Find line after "module Foo where"
  findModuleHeaderEnd src =
    let lines = String.split (String.Pattern "\n") src
        whereIdx = Array.findIndex (String.contains (String.Pattern "where")) lines
    in case whereIdx of
         Just i -> i + 2  -- Skip "where" and blank line
         Nothing -> 1     -- Fallback
```

### Step 4: Generate Import String (30 min)

```purescript
-- Generate import line from module name and items
generateImportLine :: String -> Array String -> String
generateImportLine moduleName items =
  "import " <> moduleName <> " (" <> String.joinWith ", " items <> ")"

-- Extract import items from RequiredImport
getImportItem :: RequiredImport -> Maybe String
getImportItem req = req.importItem
```

### Step 5: Insert Import (30 min)

```purescript
-- Insert a line at specific position
insertLineAt :: String -> Int -> String -> String
insertLineAt source lineNum newLine =
  let lines = String.split (String.Pattern "\n") source
      before = Array.take lineNum lines
      after = Array.drop lineNum lines
  in String.joinWith "\n" (before <> [newLine] <> after)
```

### Step 6: Implement MVP processImports (30 min)

```purescript
processImports :: String -> String -> Array RequiredImport 
               -> { linesAdded :: Int, replacement :: String, source :: String }
processImports source replacement requiredImports =
  case getExistingImports source of
    Left _ -> 
      -- Can't parse, return unchanged
      { linesAdded: 0, replacement, source }
    
    Right existingImports ->
      -- Get unique modules we need to import
      let modulesToAdd = 
            requiredImports 
              # Array.mapMaybe (\r -> 
                  if not (moduleAlreadyImported existingImports r.moduleName)
                    then Just r
                    else Nothing)
              # Array.nubByEq (\a b -> a.moduleName == b.moduleName)
      
      in if Array.null modulesToAdd
         then { linesAdded: 0, replacement, source }
         else
           let 
             -- Group imports by module
             importGroups = modulesToAdd 
               # Array.groupBy (\a b -> a.moduleName == b.moduleName)
             
             -- Generate import lines
             importLines = importGroups # Array.mapMaybe \group ->
               case Array.head group of
                 Nothing -> Nothing
                 Just first ->
                   let items = group # Array.mapMaybe getImportItem
                   in Just $ generateImportLine first.moduleName items
             
             -- Insert at correct position
             insertPos = findImportInsertLine source
             newSource = Array.foldl 
               (\src line -> insertLineAt src insertPos line) 
               source 
               importLines
             
           in { linesAdded: Array.length importLines
              , replacement
              , source: newSource
              }
```

**Test**: Run UseTupleNested rule with `--fix` and verify it adds import line.

---

## Level 2: Add Merging (1-2 hours)

**Goal**: When module already imported, add items to existing import.

### Key Functions Needed:

```purescript
-- Find existing import declaration
findImport :: Array ImportDecl Void -> String -> Maybe ImportDecl Void

-- Extract line number of import
getImportLineNumber :: String -> ImportDecl Void -> Maybe Int

-- Parse existing import items from source
extractImportItems :: String -> Int -> Array String

-- Merge new items with existing
mergeImportItems :: Array String -> Array String -> Array String
mergeImportItems existing new =
  Array.nub (existing <> new)  -- Simple dedup for now

-- Replace import line in source
replaceImportLine :: String -> Int -> String -> String
```

---

## Level 3: Handle Type Imports (1-2 hours)

**Goal**: Properly handle `type (/\)` vs `(/\)`.

### Detection:

```purescript
data ImportItemType = TypeImport String | ValueImport String

parseImportItem :: String -> ImportItemType
parseImportItem item =
  if String.take 5 item == "type "
    then TypeImport (String.drop 5 item)
    else ValueImport item

-- Format import list with types
formatImportList :: Array ImportItemType -> String
formatImportList items =
  let strs = items <#> case _ of
        TypeImport t -> "type " <> t
        ValueImport v -> v
  in String.joinWith ", " strs
```

---

## Testing Strategy

### Unit Tests
Add to `test/Test/Main.purs`:

```purescript
testImportAddition :: Effect Unit
testImportAddition = do
  -- Level 1: Add new import
  assertFixAddsImport 
    "module Test where\nimport Prelude\nx = Tuple 1 2"
    "import Data.Tuple.Nested ((/\\))"
  
  -- Level 2: Merge with existing
  assertFixMergesImport
    "module Test where\nimport Data.Tuple (Tuple)\nx = Tuple 1 2"
    "import Data.Tuple (Tuple, (/\\))"
  
  -- Level 3: Type imports
  assertFixAddsTypeImport
    "module Test where\nimport Data.Tuple\nfoo :: Tuple Int String"
    "import Data.Tuple.Nested (type (/\\))"
```

### Manual Testing

```bash
# Create test file
cat > /tmp/test.purs << 'EOF'
module Test where

import Prelude

x = Tuple "hello" 42
EOF

# Run linter with fix
npm run dist
node dist/purslint.js --fix /tmp/test.purs

# Check result
cat /tmp/test.purs
# Should now have: import Data.Tuple.Nested ((/\))
```

---

## Common Pitfalls

1. **Off-by-one errors**: Line numbers are 0-indexed in CST, but humans count from 1
2. **Range shifting**: Must return correct `linesAdded` for Fix.applyAllFixes to work
3. **Duplicate imports**: Always check if item already exists before adding
4. **Type vs value**: Must preserve `type` keyword
5. **Operator syntax**: Operators need parentheses: `(/\)` not `/\`

---

## Success Metrics

- [ ] MVP: `node dist/purslint.js --fix` adds missing imports
- [ ] Golden tests show import additions
- [ ] No duplicate imports created
- [ ] `linesAdded` accurate (verify range shifting works)
- [ ] All existing tests still pass

---

## Time Estimates

- **MVP (Level 1)**: 2-3 hours
- **Merging (Level 2)**: 1-2 hours  
- **Type imports (Level 3)**: 1-2 hours
- **Testing & debugging**: 2-3 hours
- **Total**: 6-10 hours of focused work

---

## Getting Started

1. Start with MVP - get *something* working first
2. Test early and often with real files
3. Use `Debug.trace` to understand what's happening
4. Don't worry about perfect formatting initially
5. Iterate: working > perfect

Good luck! 🚀
