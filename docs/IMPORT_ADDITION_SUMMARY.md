# Import Addition: Executive Summary

## What We're Building

When purslint suggests a fix that requires an import (like rewriting `Tuple a b` to `a /\ b`), automatically add or update the import statement:

```purescript
-- BEFORE running --fix
module Test where
import Prelude
x = Tuple "hello" 42

-- AFTER running --fix
module Test where
import Prelude
import Data.Tuple.Nested ((/\))
x = "hello" /\ 42
```

## Current State

✅ **Working**:
- Rules identify needed imports and store in `requiredImports` field
- Fix infrastructure calls `processImports` function
- Range shifting mechanism exists (`linesAdded`)

❌ **Not Working**:
- `processImports` is a no-op (returns unchanged source)
- No imports are added or merged
- Golden tests document expected behavior but it doesn't happen

## The Plan

### Three Levels of Implementation

#### **Level 1: MVP** (2-3 hours)
Add new import when module not imported:
- Parse source to find existing imports
- Check if module already imported
- If not, insert new import line
- Return correct `linesAdded` count

**Output**: Basic import addition works

#### **Level 2: Merging** (1-2 hours)
Merge items into existing imports:
- Find existing import for module
- Extract current import items
- Merge new items (deduplicate)
- Replace import line in source

**Output**: No duplicate import lines

#### **Level 3: Type Imports** (1-2 hours)
Handle `type (/\)` vs `(/\)`:
- Detect type imports (`type` keyword)
- Format correctly in import list
- Keep types and values together

**Output**: Full functionality

### Total Effort: 6-10 hours

## Key Files

| File | Purpose | Status |
|------|---------|--------|
| `lib/purslint/src/Purslint/ImportFix.purs` | Main implementation | Needs work ⚠️ |
| `lib/purslint/src/Purslint/Fix.purs` | Calls processImports | Working ✅ |
| `lib/purslint/src/Purslint/Imports.purs` | Import parsing utilities | Working ✅ |
| `test/Test/Main.purs` | Tests | Needs import tests ⚠️ |

## Architecture

```
Rule detects issue
  ↓
Populates requiredImports: [{ moduleName, importItem, ... }]
  ↓
Fix.applyFix calls processImports(source, replacement, requiredImports)
  ↓
processImports returns { source, replacement, linesAdded }
  ↓
Fix.applyFix shifts ranges by linesAdded
  ↓
Fix.applyFix replaces code at shifted range
  ↓
Result: Code fixed + imports added
```

## Technical Challenges

1. **Parsing**: Must parse PureScript to find import section (use existing CST parser)
2. **Positioning**: Find where to insert (after last import or after module header)
3. **Merging**: Combine with existing imports without duplicates
4. **Type imports**: Handle `type (/\)` special syntax
5. **Range shifting**: Accurate `linesAdded` count for subsequent fixes

## Example: UseTupleNested

```purescript
// Rule detects
Tuple "hello" 42

// Suggests fix
"hello" /\ 42

// With requiredImports
[{ moduleName: "Data.Tuple.Nested"
 , importItem: Just "(/\\)"
 , codeText: Just "(/\\)"
 , qualifier: Nothing
}]

// processImports should:
// 1. Check if "Data.Tuple.Nested" imported → No
// 2. Generate: import Data.Tuple.Nested ((/\))
// 3. Insert after existing imports
// 4. Return linesAdded: 1
// 5. Fix.applyFix shifts code ranges down by 1 line
// 6. Replaces Tuple "hello" 42 at shifted range
```

## Success Criteria

- [ ] `purslint --fix` adds import lines automatically
- [ ] No duplicate imports created  
- [ ] Golden tests show imports in output
- [ ] Existing tests still pass
- [ ] Works for UseTupleNested rule (and others with requiredImports)

## Next Steps

1. **Read**: Review the detailed plan in `IMPORT_ADDITION_PLAN.md`
2. **Start**: Follow MVP steps in `IMPORT_ADDITION_ROADMAP.md`
3. **Test**: Create test file, run `--fix`, verify import added
4. **Iterate**: Get MVP working, then add merging, then types
5. **Document**: Update golden test docs with actual import addition

## Resources

- **Detailed Plan**: `docs/IMPORT_ADDITION_PLAN.md` (comprehensive phases)
- **Quick Start**: `docs/IMPORT_ADDITION_ROADMAP.md` (step-by-step MVP)
- **Current Tests**: `TUPLE_NESTED_TESTS.md` (shows expected behavior)
- **Related**: `docs/IMPORT_CHECKING_PLAN.md` (different feature)

## Questions?

**Q: Why not just string manipulation?**
A: Need to parse source to find correct insertion point and avoid breaking code.

**Q: What if I can't parse the source?**
A: Fallback: return unchanged. Better to skip import than break the file.

**Q: How do I test this?**
A: Create a `.purs` file with Tuple, run `purslint --fix`, check if import added.

**Q: What about qualified imports?**
A: Future enhancement. Current rules only need unqualified imports.

**Q: Multiple imports needed?**
A: `processImports` receives array of RequiredImport. Group by module, handle all at once.

---

**Ready to start?** Open `IMPORT_ADDITION_ROADMAP.md` and begin with Level 1 MVP! 🚀
