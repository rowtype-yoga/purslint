# Import Addition Implementation Plan

## Goal

Implement the `processImports` function in `Purslint.ImportFix` to automatically add or merge imports when applying lint fixes.

## Current State

### What Works
- Rules populate `requiredImports` field with correct structure:
  ```purescript
  { moduleName: "Data.Tuple.Nested"
  , importItem: Just "(/\\)"  -- or Just "type (/\\)"
  , codeText: Just "(/\\)"
  , qualifier: Nothing
  }
  ```
- `Fix.applyFix` and `Fix.applyAllFixes` call `processImports`
- Range shifting works: `shiftRange` adjusts line numbers based on `linesAdded`

### What Doesn't Work
- `processImports` is a no-op - just returns original source
- No import lines are added or merged
- `linesAdded` is always 0

## Implementation Plan

### Phase 1: Basic Infrastructure (Day 1-2)

#### 1.1 Parse Module Structure
**File**: `lib/purslint/src/Purslint/ImportFix.purs`

Create helper functions to parse the module and locate imports:

```purescript
-- Parse source to get CST Module
parseSourceModule :: String -> Either String (Module Void)

-- Extract import declarations from module
getImportDecls :: Module Void -> Array ImportDecl Void

-- Find position where imports end (line number)
findImportEndPosition :: String -> Module Void -> Int

-- Get module header end position (after "where")
getModuleHeaderEnd :: Module Void -> Int
```

**Why**: We need to know where to insert new imports (after existing imports, or after module header if no imports).

#### 1.2 Import Detection
Create functions to check if an import already exists:

```purescript
-- Check if module is already imported
hasImportFor :: Array ImportDecl Void -> String -> Boolean

-- Find existing import for a module
findImportDecl :: Array ImportDecl Void -> String -> Maybe (ImportDecl Void)

-- Check if specific item is imported from module
hasImportItem :: ImportDecl Void -> String -> Boolean
```

**Why**: Avoid duplicate imports and know when to merge vs add new line.

### Phase 2: Import Generation (Day 2-3)

#### 2.1 Generate Import Statements
Create functions to format import declarations:

```purescript
-- Generate a complete import line
generateImport :: String -> Array String -> String
-- Example: "Data.Tuple.Nested" ["(/\\)", "type (/\\)"]
-- Result: "import Data.Tuple.Nested ((/\\), type (/\\))"

-- Parse import item to detect type imports
parseImportItem :: String -> ImportItem
data ImportItem 
  = ValueImport String
  | TypeImport String
  | TypeOpImport String
  | ValueOpImport String

-- Group import items by type
groupImportItems :: Array String -> 
  { values :: Array String
  , types :: Array String
  , operators :: Array String
  , typeOperators :: Array String
  }
```

**Why**: Need to format imports correctly with proper syntax for types, values, and operators.

#### 2.2 Handle Type Imports
Type imports have special syntax:

```purescript
-- "type (/\\)" -> TypeOpImport "/\\"
-- "type Tuple" -> TypeImport "Tuple"  
-- "(/\\)" -> ValueOpImport "/\\"
-- "map" -> ValueImport "map"
```

**Why**: PureScript distinguishes between `type Foo` (type import) and `Foo` (value import).

### Phase 3: Import Merging (Day 3-4)

#### 3.1 Merge Logic
When an import already exists, merge new items:

```purescript
-- Merge new items into existing import
mergeImportDecl :: ImportDecl Void -> Array String -> String
-- Example existing: "import Data.Tuple (Tuple(..))"
-- Add: ["(/\\)", "type (/\\)"]
-- Result: "import Data.Tuple (Tuple(..), (/\\), type (/\\))"

-- Extract existing import list from source
extractImportList :: String -> ImportDecl Void -> Array String

-- Deduplicate and sort import items
deduplicateImports :: Array String -> Array String
```

**Why**: Don't duplicate imports that already exist; maintain readable import lists.

#### 3.2 Import Formatting
Preserve code style:

```purescript
-- Format import list (single line vs multi-line)
formatImportList :: Array String -> String
-- If < 80 chars: "import Foo (a, b, c)"
-- If > 80 chars: split across lines with proper indent

-- Determine if import uses parentheses
hasParentheses :: ImportDecl Void -> Boolean
```

**Why**: Generated imports should match project style.

### Phase 4: Source Modification (Day 4-5)

#### 4.1 Insert/Replace Imports
Implement the actual source modification:

```purescript
-- Insert new import line at position
insertImportAt :: String -> Int -> String -> String
-- Takes: source, line number, import text
-- Returns: modified source

-- Replace import line
replaceImport :: String -> ImportDecl Void -> String -> String
-- Takes: source, old import, new import text
-- Returns: modified source with replacement

-- Calculate lines added (for range shifting)
countLinesAdded :: String -> String -> Int
```

**Why**: Core functionality to modify the source file.

#### 4.2 Main processImports Implementation

```purescript
processImports :: String -> String -> Array RequiredImport 
               -> { linesAdded :: Int
                  , replacement :: String
                  , source :: String
                  }
processImports source replacement requiredImports = do
  -- 1. Parse source to get module
  case parseSourceModule source of
    Left err -> 
      -- Fallback: can't parse, return unchanged
      { linesAdded: 0, replacement, source }
    
    Right mod -> do
      let existingImports = getImportDecls mod
      
      -- 2. Group required imports by module
      let importsByModule = groupByModule requiredImports
      
      -- 3. For each required module:
      let results = importsByModule # map \{ moduleName, items } ->
        case findImportDecl existingImports moduleName of
          -- Module already imported: merge items
          Just existing ->
            if allItemsPresent existing items
              then { action: NoChange }
              else { action: Merge existing items }
          
          -- Module not imported: add new import
          Nothing ->
            { action: Add moduleName items }
      
      -- 4. Apply changes and count lines
      let { newSource, linesAdded } = applyImportChanges source results
      
      { linesAdded, replacement, source: newSource }
```

**Why**: Orchestrates all the pieces into working import addition.

### Phase 5: Edge Cases & Testing (Day 5-6)

#### 5.1 Handle Edge Cases

1. **No existing imports**: Insert after module header
2. **Open imports**: `import Foo` without list - check if items are implicitly available
3. **Hiding imports**: `import Foo hiding (...)` - complex to merge
4. **Qualified imports**: Should not merge with unqualified
5. **Multiple same module imports**: Rare but possible
6. **Comment preservation**: Don't break import comments
7. **Operator precedence**: Handle `/\` vs other operators

#### 5.2 Fallback Strategy

When in doubt, be conservative:
- If can't parse → return unchanged (no import added)
- If can't merge cleanly → return unchanged
- If uncertain about existing item → don't add duplicate

**Why**: Better to skip import addition than break the file.

### Phase 6: Integration & Testing (Day 6-7)

#### 6.1 Update Tests

Add tests to `test/Test/Main.purs`:

```purescript
-- Test: Add import when missing
assertImportAdded "Add Data.Tuple.Nested import"
  ("module Test where\n\nimport Prelude\n\nx = Tuple 1 2")
  ("module Test where\n\nimport Prelude\nimport Data.Tuple.Nested ((/\\))\n\nx = 1 /\\ 2")

-- Test: Merge into existing import
assertImportAdded "Merge into existing Tuple import"
  ("module Test where\n\nimport Data.Tuple (Tuple(..))\n\nx = Tuple 1 2")
  ("module Test where\n\nimport Data.Tuple (Tuple(..), (/\\))\n\nx = 1 /\\ 2")

-- Test: Type import added
assertImportAdded "Add type import"
  ("module Test where\n\nimport Data.Tuple\n\nfoo :: Tuple Int String")
  ("module Test where\n\nimport Data.Tuple\nimport Data.Tuple.Nested (type (/\\))\n\nfoo :: Int /\\ String")
```

#### 6.2 Manual Testing

Test with real PureScript files:
- Run linter with `--fix` flag
- Verify imports are added correctly
- Check formatting matches project style
- Ensure no duplicate imports
- Verify nested fixes work (multiple imports needed)

## Dependencies

### PureScript Libraries Needed
- `purescript-cst` (already used) - for parsing imports
- Current imports parsing in `Purslint.Imports` module
- String manipulation utilities

### Key Files to Modify

1. **`lib/purslint/src/Purslint/ImportFix.purs`** - Main implementation
2. **`test/Test/Main.purs`** - Add import tests
3. **Documentation** - Update golden test docs

## Implementation Order (Recommended)

1. ✅ **Week 1, Day 1-2**: Phase 1 (Basic Infrastructure)
   - Parse module, find import positions
   - Simple detection functions

2. ✅ **Week 1, Day 3-4**: Phase 2 (Import Generation)
   - Format import statements
   - Handle type imports

3. ✅ **Week 1, Day 5**: Phase 3 (Import Merging)
   - Merge logic for existing imports
   - Deduplication

4. ✅ **Week 2, Day 1-2**: Phase 4 (Source Modification)
   - Implement main processImports
   - Insert/replace logic

5. ✅ **Week 2, Day 3-4**: Phase 5 (Edge Cases)
   - Handle special cases
   - Add fallback logic

6. ✅ **Week 2, Day 5**: Phase 6 (Testing)
   - Integration tests
   - Manual testing
   - Documentation

## Success Criteria

- ✅ New imports added when module not imported
- ✅ Existing imports merged when module already imported
- ✅ Type imports handled correctly (`type (/\)`)
- ✅ No duplicate imports created
- ✅ `linesAdded` count accurate for range shifting
- ✅ All existing tests still pass
- ✅ New import tests pass
- ✅ UseTupleNested golden tests show correct import addition

## Complexity Levels

### Level 1 (MVP - Start Here)
- Add new import when module not present
- Simple single-line imports only
- No merging - just append new import

### Level 2 (Useful)
- Merge into existing imports
- Handle both value and type imports
- Proper deduplication

### Level 3 (Production Ready)
- Handle all edge cases
- Preserve formatting
- Support multi-line imports
- Full test coverage

## Notes

- **Conservative approach**: When unsure, don't modify (fallback)
- **Idempotent**: Running twice should produce same result
- **Order matters**: Process imports before applying fix (Fix.purs already does this)
- **Line shifting**: Critical that `linesAdded` is accurate
- **Type safety**: Use CST types, don't just string manipulate

## Future Enhancements

1. **Smart import organization**: Group by category, sort alphabetically
2. **Multi-line formatting**: Break long import lists nicely
3. **Import optimization**: Combine separate imports from same module
4. **Qualified import handling**: Add qualified imports when needed
5. **Re-export handling**: Handle module re-exports
